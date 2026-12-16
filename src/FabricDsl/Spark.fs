namespace FabricDsl

/// Where a credential comes from. Prefer Key Vault; `Literal` is for non-secret values only.
type Secret =
    | KeyVault of vaultUrl: string * secretName: string
    | Literal of value: string

/// How an HTTP source authenticates.
type ApiAuth =
    | NoAuth
    | Bearer of token: Secret
    | ApiKeyHeader of header: string * key: Secret
    | ApiKeyQuery of param: string * key: Secret
    | Basic of user: string * password: Secret
    | OAuth2ClientCredentials of tokenUrl: string * clientId: string * clientSecret: Secret * scope: string option

/// How an HTTP source pages.
type ApiPaging =
    | NoPaging
    /// Follow a URL found in the response body at this dotted path (e.g. "next" or "links.next").
    | NextLink of path: string
    /// Increment a page-number query parameter, starting at `start`, until a page is empty.
    | PageNumber of param: string * start: int
    /// Offset/limit paging; stops when a page returns fewer than `size` records.
    | Offset of offsetParam: string * limitParam: string * size: int
    /// Read a cursor from the body at `path` and send it back as `param`.
    | Cursor of path: string * param: string

/// A declarative REST pull that lands JSON records into a DataFrame.
type ApiSource =
    { Url: string
      Method: string
      Headers: (string * string) list
      Query: (string * string) list
      Body: string option
      Auth: ApiAuth
      Paging: ApiPaging
      /// Dotted path to the record array in each response (None = the body itself).
      RecordPath: string option
      MaxPages: int
      /// Add an `_ingested_at` timestamp column.
      StampIngestTime: bool
      Into: string }

/// A tiny typed pipeline language that compiles to PySpark notebook cells.
/// It covers the "land data into Delta tables" path; use `Spark.python` for anything else.
type SparkStep =
    | ReadCsv of path: string * into: string
    | ReadFile of format: string * path: string * options: (string * string) list * into: string
    | ReadExcel of path: string * sheet: string option * into: string
    | Download of url: string * auth: ApiAuth * headers: (string * string) list * targetPath: string
    | RestApi of ApiSource
    | ReadParquet of path: string * into: string
    | ReadTable of table: string * into: string
    | Filter of df: string * condition: string
    | Select of df: string * columns: string list
    | WithColumn of df: string * name: string * expression: string
    | Join of left: string * right: string * on: string list * how: string * into: string
    | WriteDelta of df: string * table: string * overwrite: bool
    | Python of code: string

module Spark =

    let private py (s: string) = "\"" + s.Replace("\\", "\\\\").Replace("\"", "\\\"") + "\""
    let private pyList (xs: string list) = "[" + (xs |> List.map py |> String.concat ", ") + "]"

    let private pyDict (kvs: (string * string) list) =
        "{" + (kvs |> List.map (fun (k, v) -> $"{py k}: {py v}") |> String.concat ", ") + "}"

    let private secret =
        function
        | KeyVault(vault, name) -> $"notebookutils.credentials.getSecret({py vault}, {py name})"
        | Literal v -> py v

    let private ident (s: string) =
        s |> String.map (fun c -> if System.Char.IsLetterOrDigit c then c else '_')

    /// Python lines that set `_headers`, `_params` and `_auth` for an auth mode.
    let private authLines =
        function
        | NoAuth -> []
        | Bearer t -> [ $"_headers[\"Authorization\"] = \"Bearer \" + {secret t}" ]
        | ApiKeyHeader(h, k) -> [ $"_headers[{py h}] = {secret k}" ]
        | ApiKeyQuery(p, k) -> [ $"_params[{py p}] = {secret k}" ]
        | Basic(u, p) -> [ $"_auth = ({py u}, {secret p})" ]
        | OAuth2ClientCredentials(tokenUrl, clientId, cs, scope) ->
            let scopeLine =
                match scope with
                | Some s -> $", \"scope\": {py s}"
                | None -> ""

            [ $"_tok = requests.post({py tokenUrl}, data={{\"grant_type\": \"client_credentials\", \"client_id\": {py clientId}, \"client_secret\": {secret cs}{scopeLine}}}, timeout=60)"
              "_tok.raise_for_status()"
              "_headers[\"Authorization\"] = \"Bearer \" + _tok.json()[\"access_token\"]" ]

    let private requestPrelude headers auth =
        [ "import requests, json, time"
          $"_headers = {pyDict headers}"
          "_params = {}"
          "_auth = None" ]
        @ authLines auth

    let private retryingGet =
        [ "def _fdsl_request(method, url, **kw):"
          "    for _attempt in range(6):"
          "        _r = requests.request(method, url, timeout=120, **kw)"
          "        if _r.status_code in (429, 500, 502, 503, 504) and _attempt < 5:"
          "            time.sleep(float(_r.headers.get(\"Retry-After\", 2 ** _attempt)))"
          "            continue"
          "        _r.raise_for_status()"
          "        return _r" ]

    let private compileApi (a: ApiSource) =
        if System.String.IsNullOrWhiteSpace a.Url then
            invalidArg "Url" "Spark.restApi: the API URL is empty."

        let path p =
            match p with
            | Some(p: string) -> py p
            | None -> "\"\""

        let fn = "_fetch_" + ident a.Into

        let paging =
            match a.Paging with
            | NoPaging -> [ "        _url = None" ]
            | NextLink p ->
                [ $"        _next = _fdsl_get(_body, {py p})"
                  "        _url = urljoin(_url, _next) if _next else None"
                  "        _params = {k: v for k, v in _params.items() if k not in _query}" ]
            | PageNumber(p, _) ->
                [ "        if not _recs: break"
                  $"        _params[{py p}] = int(_params[{py p}]) + 1" ]
            | Offset(op, _, size) ->
                [ $"        if len(_recs) < {size}: break"
                  $"        _params[{py op}] = int(_params[{py op}]) + {size}" ]
            | Cursor(p, param) ->
                [ $"        _c = _fdsl_get(_body, {py p})"
                  "        if not _c: break"
                  $"        _params[{py param}] = _c" ]

        let pagingInit =
            match a.Paging with
            | PageNumber(p, start) -> [ $"    _params[{py p}] = {start}" ]
            | Offset(op, lp, size) -> [ $"    _params[{py op}] = 0"; $"    _params[{py lp}] = {size}" ]
            | _ -> []

        let bodyArg =
            match a.Body with
            | Some b -> $", data={py b}"
            | None -> ""

        let df =
            [ $"{a.Into} = spark.read.json(spark.sparkContext.parallelize([json.dumps(r) for r in {fn}()]))" ]
            @ (if a.StampIngestTime then
                   [ $"{a.Into} = {a.Into}.withColumn(\"_ingested_at\", F.current_timestamp())" ]
               else
                   [])

        [ "from urllib.parse import urljoin" ]
        @ retryingGet
        @ [ "def _fdsl_get(d, path):"
            "    for k in (path.split(\".\") if path else []):"
            "        d = d.get(k) if isinstance(d, dict) else None"
            "    return d"
            $"def {fn}():" ]
        @ (requestPrelude a.Headers a.Auth |> List.map (fun l -> "    " + l))
        @ [ $"    _query = {pyDict a.Query}"; "    _params.update(_query)" ]
        @ pagingInit
        @ [ $"    _url, _rows, _page = {py a.Url}, [], 0"
            $"    while _url and _page < {a.MaxPages}:"
            $"        _body = _fdsl_request({py a.Method}, _url, headers=_headers, params=_params, auth=_auth{bodyArg}).json()"
            $"        _recs = _fdsl_get(_body, {path a.RecordPath})"
            "        _recs = [_recs] if isinstance(_recs, dict) else (_recs or [])"
            "        _rows.extend(_recs)"
            "        _page += 1" ]
        @ paging
        @ [ "    return _rows" ]
        @ df
        |> String.concat "\n"

    /// Compile one step to PySpark source.
    let compileStep =
        function
        | ReadCsv(path, into) ->
            $"{into} = spark.read.option(\"header\", True).option(\"inferSchema\", True).csv({py path})"
        | ReadFile(format, path, options, into) ->
            let opts = options |> List.map (fun (k, v) -> $".option({py k}, {py v})") |> String.concat ""
            $"{into} = spark.read.format({py format}){opts}.load({py path})"
        | ReadExcel(path, sheet, into) ->
            let sheetArg =
                match sheet with
                | Some s -> py s
                | None -> "0"

            "import pandas as pd\n"
            + $"{into} = spark.createDataFrame(pd.read_excel(\"/lakehouse/default/\" + {py path}, sheet_name={sheetArg}).astype(str))"
        | Download(url, auth, headers, target) ->
            if System.String.IsNullOrWhiteSpace url then
                invalidArg "url" "Spark.download: the URL is empty."

            [ yield! requestPrelude headers auth
              yield "import os"
              yield $"_dest = \"/lakehouse/default/\" + {py target}"
              yield "os.makedirs(os.path.dirname(_dest), exist_ok=True)"
              yield $"with requests.get({py url}, headers=_headers, params=_params, auth=_auth, stream=True, timeout=300) as _r:"
              yield "    _r.raise_for_status()"
              yield "    with open(_dest, \"wb\") as _f:"
              yield "        for _chunk in _r.iter_content(1 << 20): _f.write(_chunk)" ]
            |> String.concat "\n"
        | RestApi a -> compileApi a
        | ReadParquet(path, into) -> $"{into} = spark.read.parquet({py path})"
        | ReadTable(table, into) -> $"{into} = spark.read.table({py table})"
        | Filter(df, cond) -> $"{df} = {df}.filter({py cond})"
        | Select(df, cols) -> $"{df} = {df}.select(*{pyList cols})"
        | WithColumn(df, name, expr) -> $"{df} = {df}.withColumn({py name}, F.expr({py expr}))"
        | Join(l, r, on, how, into) -> $"{into} = {l}.join({r}, on={pyList on}, how={py how})"
        | WriteDelta(df, table, overwrite) ->
            let mode = if overwrite then "overwrite" else "append"
            $"{df}.write.format(\"delta\").mode({py mode}).option(\"overwriteSchema\", True).saveAsTable({py table})"
        | Python code -> code

    /// Compile a pipeline into a single notebook cell.
    let compile (steps: SparkStep list) =
        "from pyspark.sql import functions as F\n\n"
        + (steps |> List.map compileStep |> String.concat "\n")

    // Friendly constructors for use inside the `notebook` builder.
    let readCsv path into = ReadCsv(path, into)
    let readParquet path into = ReadParquet(path, into)
    let readTable table into = ReadTable(table, into)
    let filter df condition = Filter(df, condition)
    let select df columns = Select(df, columns)
    let withColumn df name expression = WithColumn(df, name, expression)
    let join left right on into = Join(left, right, on, "inner", into)
    let leftJoin left right on into = Join(left, right, on, "left", into)
    let writeDelta df table = WriteDelta(df, table, true)
    let appendDelta df table = WriteDelta(df, table, false)
    let python code = Python code

    // Files and HTTP sources.
    /// Read CSV with explicit options, e.g. ["delimiter", ";"].
    let readCsvWith (options: (string * string) list) path into =
        ReadFile("csv", path, [ "header", "true"; "inferSchema", "true" ] @ options, into)
    let readJson path into = ReadFile("json", path, [ "multiLine", "true" ], into)
    let readExcel path into = ReadExcel(path, None, into)
    let readExcelSheet path sheet into = ReadExcel(path, Some sheet, into)
    /// Download a file over HTTP (e.g. a CSV export) into the default lakehouse, e.g. "Files/raw/x.csv".
    let download url targetPath = Download(url, NoAuth, [], targetPath)
    let downloadWith auth url targetPath = Download(url, auth, [], targetPath)
    /// Pull JSON records from a REST API into a DataFrame. Build the source with the `Api` module.
    let restApi (source: ApiSource) = RestApi source

/// Builders for credentials.
module Secret =
    /// A Key Vault secret, read at run time with notebookutils.credentials.getSecret.
    let keyVault vaultUrl secretName = KeyVault(vaultUrl, secretName)
    let literal value = Literal value

/// Pipe-friendly builders for an `ApiSource`.
module Api =
    /// GET `url` and land records into DataFrame `into`.
    let get url into =
        { Url = url
          Method = "GET"
          Headers = []
          Query = []
          Body = None
          Auth = NoAuth
          Paging = NoPaging
          RecordPath = None
          MaxPages = 1000
          StampIngestTime = true
          Into = into }

    let post url (body: string) into =
        { get url into with Method = "POST"; Body = Some body }

    let bearer token (a: ApiSource) = { a with Auth = Bearer token }
    let apiKeyHeader header key (a: ApiSource) = { a with Auth = ApiKeyHeader(header, key) }
    let apiKeyQuery param key (a: ApiSource) = { a with Auth = ApiKeyQuery(param, key) }
    let basic user password (a: ApiSource) = { a with Auth = Basic(user, password) }
    let oauth2 tokenUrl clientId clientSecret scope (a: ApiSource) =
        { a with Auth = OAuth2ClientCredentials(tokenUrl, clientId, clientSecret, scope) }
    let header name value (a: ApiSource) = { a with Headers = a.Headers @ [ name, value ] }
    let query name value (a: ApiSource) = { a with Query = a.Query @ [ name, value ] }
    /// Dotted path to the record array, e.g. "data" or "result.items".
    let records path (a: ApiSource) = { a with RecordPath = Some path }
    let nextLink path (a: ApiSource) = { a with Paging = NextLink path }
    let pageNumber param start (a: ApiSource) = { a with Paging = PageNumber(param, start) }
    let offset offsetParam limitParam size (a: ApiSource) = { a with Paging = Offset(offsetParam, limitParam, size) }
    let cursor path param (a: ApiSource) = { a with Paging = Cursor(path, param) }
    let maxPages n (a: ApiSource) = { a with MaxPages = n }
    let noIngestStamp (a: ApiSource) = { a with StampIngestTime = false }
