namespace FabricDsl

open System
open System.Security.Cryptography
open System.Text
open System.Text.Json
open System.Text.Json.Nodes

/// A file inside an item definition (path relative to the item root, UTF-8 text).
type DefinitionPart = { Path: string; Content: string }

/// Where a model reads from. Ids are GUID strings.
type OneLakeSource =
    { WorkspaceId: string
      LakehouseId: string }

module Ids =
    /// Deterministic GUID derived from a seed, so emitted files are stable between runs.
    let stable (seed: string) =
        let hash = SHA1.HashData(Encoding.UTF8.GetBytes seed)
        let bytes = Array.sub hash 0 16
        bytes[6] <- (bytes[6] &&& 0x0Fuy) ||| 0x50uy
        bytes[8] <- (bytes[8] &&& 0x3Fuy) ||| 0x80uy
        Guid(bytes).ToString()

    /// Placeholder ids used when exporting to Git, replaced by fabric-cicd at publish time.
    let placeholderWorkspace = stable "fabricdsl:workspace"
    let placeholderLakehouse (name: string) = stable $"fabricdsl:lakehouse:{name}"
    /// Placeholder id for any item, keyed by Fabric type and name.
    let placeholderItem (itemType: string) (name: string) =
        if itemType = "Lakehouse" then placeholderLakehouse name
        else stable $"fabricdsl:{itemType.ToLowerInvariant()}:{name}"

module Tmdl =

    let private simpleName = RegularExpressions.Regex("^[A-Za-z_][A-Za-z0-9_]*$")

    /// Quote a TMDL object name when it has spaces or special characters.
    let name (n: string) =
        if simpleName.IsMatch n then n else "'" + n.Replace("'", "''") + "'"

    /// DAX table reference, always quoted.
    let daxTable (t: string) = "'" + t.Replace("'", "''") + "'"
    let daxColumn (t: string) (c: string) = daxTable t + "[" + c.Replace("]", "]]") + "]"
    let daxMeasure (m: string) = "[" + m.Replace("]", "]]") + "]"

    let dataType =
        function
        | String -> "string"
        | Int64 -> "int64"
        | Double -> "double"
        | Decimal -> "decimal"
        | Boolean -> "boolean"
        | DateTime -> "dateTime"

    /// DAX for a measure. `dateTable` is the model's date table, used by time intelligence.
    let measureDax (dateTable: string option) (table: string) =
        let date = daxColumn (defaultArg dateTable "Date") "Date"
        function
        | Sum c -> $"SUM({daxColumn table c})"
        | Average c -> $"AVERAGE({daxColumn table c})"
        | Min c -> $"MIN({daxColumn table c})"
        | Max c -> $"MAX({daxColumn table c})"
        | CountRows -> $"COUNTROWS({daxTable table})"
        | DistinctCount c -> $"DISTINCTCOUNT({daxColumn table c})"
        | Dax e -> e
        | Ytd m -> $"TOTALYTD({daxMeasure m}, {date})"
        | PriorYear m -> $"CALCULATE({daxMeasure m}, SAMEPERIODLASTYEAR({date}))"
        | Divide(a, b) -> $"DIVIDE({daxMeasure a}, {daxMeasure b})"

    let private defaultMeasureFormat (t: Table) (m: Measure) =
        let colType c =
            t.Columns |> List.tryFind (fun x -> x.Name = c) |> Option.map (fun x -> x.DataType)
        match m.FormatString, m.Expression with
        | Some f, _ -> Some f
        | None, (CountRows | DistinctCount _) -> Some "#,0"
        | None, (Sum c | Average c | Min c | Max c) ->
            match colType c with
            | Some Decimal
            | Some Double -> Some "#,0.00"
            | Some Int64 -> Some "#,0"
            | _ -> None
        | None, Divide _ -> Some "0.0%"
        | None, _ -> None

    let private tag (model: string) (path: string) = Ids.stable $"{model}/{path}"

    type private Writer() =
        let sb = StringBuilder()
        member _.Line(indent: int, text: string) =
            sb.Append('\t', indent).Append(text).Append('\n') |> ignore
        member w.Description(indent: int, d: string option) =
            match d with
            | Some text ->
                for l in text.Replace("\r", "").Split('\n') do
                    w.Line(indent, "/// " + l)
            | None -> ()
        member _.Blank() = sb.Append('\n') |> ignore
        override _.ToString() = sb.ToString()

    let expressionName (lakehouse: string) = $"DirectLake - {lakehouse}"

    let private isImport (m: SemanticModel) (t: Table) = m.StorageMode = Import || t.Expression.IsSome

    /// True when the model needs a refresh after deployment (calculated or import content).
    let needsRefresh (m: SemanticModel) =
        m.DateTable.IsSome || not m.CalculationGroups.IsEmpty || m.Tables |> List.exists (isImport m)

    let database () =
        let w = Writer()
        w.Line(0, "database")
        w.Line(1, "compatibilityLevel: 1604")
        string w

    let model (m: SemanticModel) =
        let w = Writer()
        w.Description(0, m.Description)
        w.Line(0, "model Model")
        w.Line(1, $"culture: {m.Culture}")
        w.Line(1, "defaultPowerBIDataSourceVersion: powerBI_V3")
        if not m.CalculationGroups.IsEmpty then w.Line(1, "discourageImplicitMeasures")
        w.Line(1, $"sourceQueryCulture: {m.Culture}")
        w.Line(1, "dataAccessOptions")
        w.Line(2, "legacyRedirects")
        w.Line(2, "returnErrorValuesAsNull")
        w.Blank()
        for t in m.Tables do
            w.Line(0, $"ref table {name t.Name}")
        match m.DateTable with
        | Some d -> w.Line(0, $"ref table {name d.Name}")
        | None -> ()
        for cg in m.CalculationGroups do
            w.Line(0, $"ref table {name cg.Name}")
        if not m.Roles.IsEmpty then w.Blank()
        for r in m.Roles do
            w.Line(0, $"ref role {name r.Name}")
        if not m.Perspectives.IsEmpty then w.Blank()
        for p in m.Perspectives do
            w.Line(0, $"ref perspective {name p.Name}")
        w.Blank()
        w.Line(0, $"ref cultureInfo {m.Culture}")
        for tr in m.Translations do
            if tr.Culture <> m.Culture then w.Line(0, $"ref cultureInfo {tr.Culture}")
        string w

    let private hasIncremental (m: SemanticModel) = m.Tables |> List.exists (fun t -> t.RefreshPolicy.IsSome)

    let expressions (m: SemanticModel) (source: OneLakeSource) =
        match m.Lakehouse with
        | None when not (hasIncremental m) -> None
        | lakehouse ->
            let w = Writer()
            let param n (v: string) (typ: string) =
                w.Line(0, $"expression {n} = {v} meta [IsParameterQuery = true, IsParameterQueryRequired = true, Type = \"{typ}\"]")
                w.Line(1, $"""lineageTag: {tag m.Name ("expression/" + n)}""")
                w.Blank()
            match lakehouse with
            | Some lh ->
                param "WorkspaceId" $"\"{source.WorkspaceId}\"" "Text"
                param "LakehouseId" $"\"{source.LakehouseId}\"" "Text"
                if m.Tables |> List.exists (isImport m >> not) then
                    w.Line(0, $"expression {name (expressionName lh)} =")
                    w.Line(2, "let")
                    w.Line(2, "    Source = AzureStorage.DataLake(\"https://onelake.dfs.fabric.microsoft.com/\" & WorkspaceId & \"/\" & LakehouseId, [HierarchicalNavigation = true])")
                    w.Line(2, "in")
                    w.Line(2, "    Source")
                    w.Line(1, $"""lineageTag: {tag m.Name ("expression/" + expressionName lh)}""")
                    w.Blank()
            | None -> ()
            if hasIncremental m then
                param "RangeStart" "#datetime(2020, 1, 1, 0, 0, 0)" "DateTime"
                param "RangeEnd" "#datetime(2030, 1, 1, 0, 0, 0)" "DateTime"
            Some(string w)

    let private summarizeName =
        function
        | SummarizeNone -> "none"
        | SummarizeSum -> "sum"
        | SummarizeAverage -> "average"
        | SummarizeCount -> "count"
        | SummarizeMin -> "min"
        | SummarizeMax -> "max"

    /// Power Query source of an import table read from the lakehouse.
    let private importSource (t: Table) =
        let nav =
            match t.SourceSchema with
            | Some s -> $"{{[Id = \"{s}\", ItemKind = \"Schema\"]}}[Data]{{[Id = \"{t.SourceTable}\", ItemKind = \"Table\"]}}[Data]"
            | None -> $"{{[Id = \"{t.SourceTable}\", ItemKind = \"Table\"]}}[Data]"
        [ "let"
          "    Source = Lakehouse.Contents(null){[workspaceId = WorkspaceId]}[Data]{[lakehouseId = LakehouseId]}[Data],"
          $"    Data = Source{nav}"
          match t.RefreshPolicy with
          | Some p ->
              $"    , Filtered = Table.SelectRows(Data, each [{p.DateColumn}] >= RangeStart and [{p.DateColumn}] < RangeEnd)"
              "in"
              "    Filtered"
          | None ->
              "in"
              "    Data" ]

    let table (m: SemanticModel) (t: Table) =
        let w = Writer()
        let dateName = m.DateTable |> Option.map (fun d -> d.Name)
        w.Description(0, t.Description)
        w.Line(0, $"table {name t.Name}")
        w.Line(1, $"""lineageTag: {tag m.Name ("table/" + t.Name)}""")
        let srcTag =
            match t.SourceSchema with
            | Some s -> $"[{s}].[{t.SourceTable}]"
            | None -> t.SourceTable
        if t.Expression.IsNone then w.Line(1, $"sourceLineageTag: {srcTag}")
        for ms in t.Measures do
            w.Blank()
            w.Description(1, ms.Description)
            w.Line(1, $"measure {name ms.Name} = {measureDax dateName t.Name ms.Expression}")
            match defaultMeasureFormat t ms with
            | Some f -> w.Line(2, $"formatString: {f}")
            | None -> ()
            match ms.DisplayFolder with
            | Some f -> w.Line(2, $"displayFolder: {f}")
            | None -> ()
            w.Line(2, $"""lineageTag: {tag m.Name $"measure/{t.Name}/{ms.Name}"}""")
        for c in t.Columns do
            w.Blank()
            w.Description(1, c.Description)
            match c.Expression with
            | Some dax -> w.Line(1, $"column {name c.Name} = {dax}")
            | None -> w.Line(1, $"column {name c.Name}")
            w.Line(2, $"dataType: {dataType c.DataType}")
            match c.FormatString with
            | Some f -> w.Line(2, $"formatString: {f}")
            | None -> ()
            if c.IsHidden then w.Line(2, "isHidden")
            match c.DisplayFolder with
            | Some f -> w.Line(2, $"displayFolder: {f}")
            | None -> ()
            w.Line(2, $"""lineageTag: {tag m.Name $"column/{t.Name}/{c.Name}"}""")
            if c.Expression.IsNone && t.Expression.IsNone then w.Line(2, $"sourceLineageTag: {c.SourceColumn}")
            let summarize =
                match c.SummarizeBy, c.DataType with
                | Some s, _ -> summarizeName s
                | None, (Decimal | Double) -> "sum"
                | None, _ -> "none"
            w.Line(2, $"summarizeBy: {summarize}")
            match c.SortBy with
            | Some s -> w.Line(2, $"sortByColumn: {name s}")
            | None -> ()
            if c.Expression.IsNone then w.Line(2, $"sourceColumn: {c.SourceColumn}")
        for h in t.Hierarchies do
            w.Blank()
            w.Line(1, $"hierarchy {name h.Name}")
            w.Line(2, $"""lineageTag: {tag m.Name $"hierarchy/{t.Name}/{h.Name}"}""")
            for l in h.Levels do
                w.Blank()
                w.Line(2, $"level {name l}")
                w.Line(3, $"""lineageTag: {tag m.Name $"level/{t.Name}/{h.Name}/{l}"}""")
                w.Line(3, $"column: {name l}")
        match t.RefreshPolicy with
        | Some p ->
            w.Blank()
            w.Line(1, "refreshPolicy")
            w.Line(2, "policyType: basic")
            w.Line(2, "rollingWindowGranularity: year")
            w.Line(2, $"rollingWindowPeriods: {p.RollingYears}")
            w.Line(2, "incrementalGranularity: day")
            w.Line(2, $"incrementalPeriods: {p.IncrementalDays}")
            w.Line(2, "sourceExpression =")
            for l in importSource t do
                w.Line(4, l)
        | None -> ()
        w.Blank()
        match t.Expression with
        | Some mexpr ->
            w.Line(1, $"partition {name t.Name} = m")
            w.Line(2, "mode: import")
            w.Line(2, "source =")
            for l in mexpr.Replace("\r", "").Split('\n') do
                w.Line(4, l)
        | None when isImport m t ->
            w.Line(1, $"partition {name t.Name} = m")
            w.Line(2, "mode: import")
            w.Line(2, "source =")
            for l in importSource t do
                w.Line(4, l)
        | None ->
            w.Line(1, $"partition {name t.Name} = entity")
            w.Line(2, "mode: directLake")
            w.Line(2, "source")
            w.Line(3, $"entityName: {t.SourceTable}")
            match t.SourceSchema with
            | Some s -> w.Line(3, $"schemaName: {s}")
            | None -> ()
            match m.Lakehouse with
            | Some lh -> w.Line(3, $"expressionSource: {name (expressionName lh)}")
            | None -> ()
        string w

    /// A calculated calendar table (import mode, composite with Direct Lake on OneLake).
    let dateTable (m: SemanticModel) (d: DateTable) =
        let w = Writer()
        let tn = d.Name
        w.Line(0, $"table {name tn}")
        w.Line(1, $"""lineageTag: {tag m.Name ("table/" + tn)}""")
        w.Line(1, "dataCategory: Time")
        w.Blank()
        w.Line(1, "column Date")
        w.Line(2, "dataType: dateTime")
        w.Line(2, "isKey")
        w.Line(2, "formatString: Long Date")
        w.Line(2, $"""lineageTag: {tag m.Name $"column/{tn}/Date"}""")
        w.Line(2, "summarizeBy: none")
        w.Line(2, "isNameInferred")
        w.Line(2, "sourceColumn: [Date]")
        let calc (col: string) (dax: string) (dt: string) (fmt: string option) (sortBy: string option) =
            w.Blank()
            w.Line(1, $"column {name col} = {dax}")
            w.Line(2, $"dataType: {dt}")
            match fmt with
            | Some f -> w.Line(2, $"formatString: {f}")
            | None -> ()
            w.Line(2, $"""lineageTag: {tag m.Name $"column/{tn}/{col}"}""")
            w.Line(2, "summarizeBy: none")
            match sortBy with
            | Some s -> w.Line(2, $"sortByColumn: {name s}")
            | None -> ()
        let dc = daxColumn tn "Date"
        calc "Year" $"YEAR({dc})" "int64" (Some "0") None
        calc "Month Number" $"MONTH({dc})" "int64" (Some "0") None
        calc "Month" $"FORMAT({dc}, \"MMM\")" "string" None (Some "Month Number")
        calc "Quarter" $"\"Q\" & QUARTER({dc})" "string" None None
        w.Blank()
        w.Line(1, "hierarchy Calendar")
        w.Line(2, $"""lineageTag: {tag m.Name $"hierarchy/{tn}/Calendar"}""")
        for l in [ "Year"; "Quarter"; "Month"; "Date" ] do
            w.Blank()
            w.Line(2, $"level {l}")
            w.Line(3, $"""lineageTag: {tag m.Name $"level/{tn}/Calendar/{l}"}""")
            w.Line(3, $"column: {l}")
        w.Blank()
        w.Line(1, $"partition {name tn} = calculated")
        w.Line(2, "mode: import")
        w.Line(2, $"source = CALENDAR(DATE({d.FromYear}, 1, 1), DATE({d.ToYear}, 12, 31))")
        string w

    let calculationGroup (m: SemanticModel) (cg: CalculationGroup) =
        let w = Writer()
        w.Line(0, $"table {name cg.Name}")
        w.Line(1, $"""lineageTag: {tag m.Name ("table/" + cg.Name)}""")
        w.Blank()
        w.Line(1, "calculationGroup")
        w.Line(2, $"precedence: {cg.Precedence}")
        cg.Items
        |> List.iteri (fun i (item, dax) ->
            w.Blank()
            w.Line(2, $"calculationItem {name item} = {dax}")
            w.Line(3, $"ordinal: {i}"))
        w.Blank()
        w.Line(1, "column Name")
        w.Line(2, "dataType: string")
        w.Line(2, $"""lineageTag: {tag m.Name $"column/{cg.Name}/Name"}""")
        w.Line(2, "summarizeBy: none")
        w.Line(2, "sourceColumn: Name")
        w.Line(2, "sortByColumn: Ordinal")
        w.Blank()
        w.Line(1, "column Ordinal")
        w.Line(2, "dataType: int64")
        w.Line(2, "isHidden")
        w.Line(2, $"""lineageTag: {tag m.Name $"column/{cg.Name}/Ordinal"}""")
        w.Line(2, "summarizeBy: sum")
        w.Line(2, "sourceColumn: Ordinal")
        w.Blank()
        w.Line(1, $"partition {name cg.Name} = calculationGroup")
        w.Line(2, "source")
        string w

    let role (r: ModelRole) =
        let w = Writer()
        w.Line(0, $"role {name r.Name}")
        w.Line(1, "modelPermission: read")
        let tables =
            (r.Filters |> List.map fst) @ (r.HiddenColumns |> List.map fst) |> List.distinct
        for t in tables do
            w.Blank()
            match r.Filters |> List.tryFind (fun (x, _) -> x = t) with
            | Some(_, f) -> w.Line(1, $"tablePermission {name t} = {f}")
            | None -> w.Line(1, $"tablePermission {name t}")
            for (_, c) in r.HiddenColumns |> List.filter (fun (x, _) -> x = t) do
                w.Line(2, $"columnPermission {name c} = none")
        for mem in r.Members do
            w.Blank()
            w.Line(1, $"member {name mem}")
            w.Line(2, "identityProvider: AzureAD")
        string w

    let perspective (p: Perspective) =
        let w = Writer()
        w.Line(0, $"perspective {name p.Name}")
        for t in p.Tables do
            w.Blank()
            w.Line(1, $"perspectiveTable {name t}")
            w.Line(2, "includeAll")
        string w

    let culture (tr: Translation) =
        let w = Writer()
        w.Line(0, $"cultureInfo {tr.Culture}")
        w.Blank()
        w.Line(1, "translations")
        w.Line(2, "model Model")
        let byTable =
            tr.Captions
            |> List.map (fun (key, caption) ->
                match key.IndexOf '.' with
                | i when i > 0 -> key.Substring(0, i), Some(key.Substring(i + 1)), caption
                | _ -> key, None, caption)
            |> List.groupBy (fun (t, _, _) -> t)
        for (t, entries) in byTable do
            w.Line(3, $"table {name t}")
            for (_, sub, caption) in entries do
                match sub with
                | None -> w.Line(4, $"caption: {caption}")
                | Some _ -> ()
            for (_, sub, caption) in entries do
                match sub with
                | Some s ->
                    w.Line(4, $"column {name s}")
                    w.Line(5, $"caption: {caption}")
                | None -> ()
        string w

    /// Translations reference measures and columns differently; fix up measure entries.
    let private cultureFor (m: SemanticModel) (tr: Translation) =
        let isMeasure t f =
            m.Tables |> List.exists (fun x -> x.Name = t && x.Measures |> List.exists (fun y -> y.Name = f))
        let text = culture tr
        tr.Captions
        |> List.fold
            (fun (acc: string) (key, _) ->
                match key.IndexOf '.' with
                | i when i > 0 && isMeasure (key.Substring(0, i)) (key.Substring(i + 1)) ->
                    let f = key.Substring(i + 1)
                    acc.Replace($"\t\t\t\tcolumn {name f}\n", $"\t\t\t\tmeasure {name f}\n")
                | _ -> acc)
            text

    let relationships (m: SemanticModel) =
        match m.Relationships with
        | [] -> None
        | rs ->
            let w = Writer()
            for r in rs do
                w.Line(0, $"""relationship {Ids.stable $"{m.Name}/rel/{r.FromTable}.{r.FromColumn}->{r.ToTable}.{r.ToColumn}"}""")
                if r.Cardinality = OneToOne then w.Line(1, "fromCardinality: one")
                w.Line(1, $"fromColumn: {name r.FromTable}.{name r.FromColumn}")
                w.Line(1, $"toColumn: {name r.ToTable}.{name r.ToColumn}")
                w.Blank()
            Some(string w)

    let fileName (n: string) =
        let bad = IO.Path.GetInvalidFileNameChars()
        String(n.ToCharArray() |> Array.map (fun ch -> if Array.contains ch bad then '_' else ch))

    /// Every part of a semantic model definition in TMDL format (no ".platform").
    let render (source: OneLakeSource) (m: SemanticModel) : DefinitionPart list =
        [ { Path = "definition.pbism"
            Content = "{\n  \"version\": \"4.2\",\n  \"settings\": {}\n}\n" }
          { Path = "definition/database.tmdl"; Content = database () }
          { Path = "definition/model.tmdl"; Content = model m }
          match expressions m source with
          | Some e -> { Path = "definition/expressions.tmdl"; Content = e }
          | None -> ()
          match relationships m with
          | Some r -> { Path = "definition/relationships.tmdl"; Content = r }
          | None -> ()
          for t in m.Tables do
              { Path = $"definition/tables/{fileName t.Name}.tmdl"
                Content = table m t }
          match m.DateTable with
          | Some d ->
              { Path = $"definition/tables/{fileName d.Name}.tmdl"
                Content = dateTable m d }
          | None -> ()
          for cg in m.CalculationGroups do
              { Path = $"definition/tables/{fileName cg.Name}.tmdl"
                Content = calculationGroup m cg }
          for r in m.Roles do
              { Path = $"definition/roles/{fileName r.Name}.tmdl"
                Content = role r }
          for p in m.Perspectives do
              { Path = $"definition/perspectives/{fileName p.Name}.tmdl"
                Content = perspective p }
          for tr in m.Translations do
              { Path = $"definition/cultures/{fileName tr.Culture}.tmdl"
                Content = cultureFor m tr } ]

/// Resolves ids of other items while rendering definitions: real ids when deploying,
/// placeholders when exporting to Git.
type IdResolver =
    { WorkspaceId: string
      /// (Fabric item type, display name) -> id
      ItemId: string -> string -> string
      /// Connection alias or id -> id
      ConnectionId: string -> string }

module Definitions =

    let private indented = JsonSerializerOptions(WriteIndented = true)
    let private json (n: JsonNode) = n.ToJsonString(indented) + "\n"
    let private str (s: string) = JsonValue.Create s :> JsonNode
    let private obj (props: (string * JsonNode) list) =
        let o = JsonObject()
        for (k, v) in props do
            o[k] <- v
        o :> JsonNode
    let private arr (xs: JsonNode seq) =
        let a = JsonArray()
        for x in xs do
            a.Add x
        a :> JsonNode

    /// The ".platform" file used by Fabric Git integration and fabric-cicd.
    let platform (itemType: string) (displayName: string) =
        let esc (s: string) = s.Replace("\\", "\\\\").Replace("\"", "\\\"")
        $"""{{
  "$schema": "https://developer.microsoft.com/json-schemas/fabric/gitIntegration/platformProperties/2.0.0/schema.json",
  "metadata": {{
    "type": "{itemType}",
    "displayName": "{esc displayName}"
  }},
  "config": {{
    "version": "2.0",
    "logicalId": "{Ids.stable ($"{itemType}/{displayName}")}"
  }}
}}
"""

    /// Fabric notebook source format ("notebook-content.py").
    /// `environment` is (environment id, workspace id).
    let notebookWith (n: Notebook) (lakehouse: (string * OneLakeSource) option) (environment: (string * string) option) =
        let sb = StringBuilder()
        let line (s: string) = sb.Append(s).Append('\n') |> ignore
        line "# Fabric notebook source"
        line ""
        line "# METADATA ********************"
        line ""
        line "# META {"
        line "# META   \"kernel_info\": {"
        line "# META     \"name\": \"synapse_pyspark\""
        if lakehouse.IsNone && environment.IsNone then
            line "# META   }"
        else
            line "# META   },"
            line "# META   \"dependencies\": {"
            match lakehouse with
            | Some(name, src) ->
                line "# META     \"lakehouse\": {"
                line $"# META       \"default_lakehouse\": \"{src.LakehouseId}\","
                line $"# META       \"default_lakehouse_name\": \"{name}\","
                line $"# META       \"default_lakehouse_workspace_id\": \"{src.WorkspaceId}\""
                line (if environment.IsSome then "# META     }," else "# META     }")
            | None -> ()
            match environment with
            | Some(envId, wsId) ->
                line "# META     \"environment\": {"
                line $"# META       \"environmentId\": \"{envId}\","
                line $"# META       \"workspaceId\": \"{wsId}\""
                line "# META     }"
            | None -> ()
            line "# META   }"
        line "# META }"
        for cell in n.Cells do
            line ""
            line "# CELL ********************"
            line ""
            line (cell.TrimEnd())
            line ""
            line "# METADATA ********************"
            line ""
            line "# META {"
            line "# META   \"language\": \"python\","
            line "# META   \"language_group\": \"synapse_pyspark\""
            line "# META }"
        [ { Path = "notebook-content.py"; Content = string sb } ]

    let notebook (n: Notebook) (lakehouse: (string * OneLakeSource) option) = notebookWith n lakehouse None

    /// The JSON body of a shortcut, as used by the OneLake shortcuts API.
    /// `withType` adds the "type" discriminator used by lakehouse Git definitions.
    let shortcutJson (ids: IdResolver) (withType: bool) (s: Shortcut) =
        let kind, target =
            match s.Target with
            | OneLake(ws, item, path) ->
                let wsId, itemId =
                    match ws with
                    | Some w -> w, item
                    | None ->
                        // A same-app item: lakehouse first, then any other item type with that name.
                        ids.WorkspaceId, ids.ItemId "Lakehouse" item
                "OneLake", obj [ "workspaceId", str wsId; "itemId", str itemId; "path", str path ]
            | AdlsGen2(loc, sub, conn) ->
                "AdlsGen2", obj [ "location", str loc; "subpath", str sub; "connectionId", str (ids.ConnectionId conn) ]
            | AmazonS3(loc, sub, conn) ->
                "AmazonS3", obj [ "location", str loc; "subpath", str sub; "connectionId", str (ids.ConnectionId conn) ]
            | GoogleCloudStorage(loc, sub, conn) ->
                "GoogleCloudStorage",
                obj [ "location", str loc; "subpath", str sub; "connectionId", str (ids.ConnectionId conn) ]
        let key = Char.ToLowerInvariant(kind[0]).ToString() + kind.Substring 1
        let t =
            obj [ if withType then "type", str kind
                  key, target ]
        obj [ "name", str s.Name; "path", str s.Path; "target", t ]

    let lakehouseMetadata (l: Lakehouse) =
        [ { Path = "lakehouse.metadata.json"
            Content = if l.EnableSchemas then "{\n  \"defaultSchema\": \"dbo\"\n}\n" else "{}\n" } ]

    /// Lakehouse definition for Git export, including shortcuts.
    let lakehouseGit (ids: IdResolver) (l: Lakehouse) =
        [ yield! lakehouseMetadata l
          if not l.Shortcuts.IsEmpty then
              { Path = "shortcuts.metadata.json"
                Content = json (arr (l.Shortcuts |> List.map (shortcutJson ids true))) } ]

    let private activityName =
        function
        | NotebookActivity(n, _) -> $"Run {n}"
        | RefreshActivity m -> $"Refresh {m}"
        | InvokePipelineActivity p -> $"Invoke {p}"
        | WaitActivity s -> $"Wait {s}s"
        | CustomActivity(n, _) -> n

    /// "pipeline-content.json". Activities run in sequence, each on success of the previous one.
    let pipeline (ids: IdResolver) (p: Pipeline) =
        let names =
            p.Activities
            |> List.mapi (fun i a ->
                let n = activityName a
                if p.Activities |> List.take i |> List.exists (fun x -> activityName x = n) then $"{n} {i + 1}" else n)
        let policy () =
            obj [ "timeout", str "0.12:00:00"
                  "retry", JsonValue.Create 0
                  "retryIntervalInSeconds", JsonValue.Create 30
                  "secureOutput", JsonValue.Create false
                  "secureInput", JsonValue.Create false ]
        let activities =
            p.Activities
            |> List.mapi (fun i a ->
                let depends =
                    if i = 0 then arr []
                    else
                        arr [ obj [ "activity", str names[i - 1]; "dependencyConditions", arr [ str "Succeeded" ] ] ]
                let body: JsonNode =
                    match a with
                    | NotebookActivity(nb, ps) ->
                        obj [ "type", str "TridentNotebook"
                              "policy", policy ()
                              "typeProperties",
                              obj [ "notebookId", str (ids.ItemId "Notebook" nb)
                                    "workspaceId", str ids.WorkspaceId
                                    "parameters",
                                    obj [ for (k, v) in ps -> k, obj [ "value", str v; "type", str "string" ] ] ] ]
                    | RefreshActivity m ->
                        obj [ "type", str "PBISemanticModelRefresh"
                              "policy", policy ()
                              "typeProperties",
                              obj [ "method", str "post"
                                    "groupId", str ids.WorkspaceId
                                    "datasetId", str (ids.ItemId "SemanticModel" m)
                                    "commitMode", str "Transactional"
                                    "waitOnCompletion", JsonValue.Create true
                                    "operationType", str "SemanticModelRefresh" ] ]
                    | InvokePipelineActivity x ->
                        obj [ "type", str "ExecutePipeline"
                              "policy", obj [ "secureInput", JsonValue.Create false ]
                              "typeProperties",
                              obj [ "pipeline",
                                    obj [ "referenceName", str (ids.ItemId "DataPipeline" x)
                                          "type", str "PipelineReference" ]
                                    "waitOnCompletion", JsonValue.Create true ] ]
                    | WaitActivity s -> obj [ "type", str "Wait"; "typeProperties", obj [ "waitTimeInSeconds", JsonValue.Create s ] ]
                    | CustomActivity(_, raw) -> JsonNode.Parse raw
                body["name"] <- str names[i]
                body["dependsOn"] <- depends
                body)
        [ { Path = "pipeline-content.json"
            Content = json (obj [ "properties", obj [ "activities", arr activities ] ]) } ]

    let private schema (path: string) =
        str $"https://developer.microsoft.com/json-schemas/fabric/item/report/definition/{path}/schema.json"

    /// A thin PBIR report bound to a semantic model.
    /// `modelRef` is Choice1Of2 model id (REST) or Choice2Of2 relative path (Git).
    let report (m: SemanticModel) (modelRef: Choice<string, string>) (r: Report) =
        let isMeasure (field: string) =
            match field.IndexOf '.' with
            | i when i > 0 ->
                let t, f = field.Substring(0, i), field.Substring(i + 1)
                m.Tables |> List.exists (fun x -> x.Name = t && x.Measures |> List.exists (fun y -> y.Name = f))
            | _ -> false
        let fieldRef (field: string) =
            let i = field.IndexOf '.'
            let t, f = field.Substring(0, i), field.Substring(i + 1)
            let inner = obj [ "Expression", obj [ "SourceRef", obj [ "Entity", str t ] ]; "Property", str f ]
            obj [ "field", obj [ (if isMeasure field then "Measure" else "Column"), inner ]; "queryRef", str field ]
        let visualJson (id: string) (i: int) (v: Visual) =
            let typ, roles =
                match v with
                | Card x -> "card", [ "Values", [ x ] ]
                | BarChart(x, c) -> "clusteredBarChart", [ "Category", [ c ]; "Y", [ x ] ]
                | ColumnChart(x, c) -> "clusteredColumnChart", [ "Category", [ c ]; "Y", [ x ] ]
                | LineChart(x, c) -> "lineChart", [ "Category", [ c ]; "Y", [ x ] ]
                | TableVisual xs -> "tableEx", [ "Values", xs ]
                | Slicer x -> "slicer", [ "Values", [ x ] ]
            let col, row = i % 2, i / 2
            obj [ "$schema", schema "visualContainer/2.0.0"
                  "name", str id
                  "position",
                  obj [ "x", JsonValue.Create(20 + col * 630)
                        "y", JsonValue.Create(20 + row * 340)
                        "z", JsonValue.Create(i * 1000)
                        "width", JsonValue.Create 610
                        "height", JsonValue.Create 320 ]
                  "visual",
                  obj [ "visualType", str typ
                        "query",
                        obj [ "queryState",
                              obj [ for (role, fields) in roles ->
                                        role, obj [ "projections", arr (fields |> List.map fieldRef) ] ] ] ] ]
        let datasetRef =
            match modelRef with
            | Choice1Of2 id -> obj [ "byConnection", obj [ "connectionString", str $"semanticmodelid={id}" ] ]
            | Choice2Of2 path -> obj [ "byPath", obj [ "path", str path ] ]
        let pageId (p: ReportPage) = (Ids.stable $"{r.Name}/page/{p.Name}").Replace("-", "").Substring(0, 20)
        [ { Path = "definition.pbir"
            Content = json (obj [ "version", str "4.0"; "datasetReference", datasetRef ]) }
          { Path = "definition/version.json"
            Content = json (obj [ "$schema", schema "versionMetadata/1.0.0"; "version", str "2.0.0" ]) }
          { Path = "definition/report.json"
            Content =
              json (
                  obj [ "$schema", schema "report/3.0.0"
                        "themeCollection", obj []
                        "layoutOptimization", str "None" ]
              ) }
          { Path = "definition/pages/pages.json"
            Content =
              json (
                  obj [ "$schema", schema "pagesMetadata/1.0.0"
                        "pageOrder", arr (r.Pages |> List.map (pageId >> str))
                        "activePageName", str (pageId r.Pages.Head) ]
              ) }
          for p in r.Pages do
              let pid = pageId p
              { Path = $"definition/pages/{pid}/page.json"
                Content =
                  json (
                      obj [ "$schema", schema "page/2.0.0"
                            "name", str pid
                            "displayName", str p.Name
                            "displayOption", str "FitToPage"
                            "height", JsonValue.Create 720
                            "width", JsonValue.Create 1280 ]
                  ) }
              for (i, v) in List.indexed p.Visuals do
                  let vid = (Ids.stable $"{r.Name}/{p.Name}/visual/{i}").Replace("-", "").Substring(0, 20)
                  { Path = $"definition/pages/{pid}/visuals/{vid}/visual.json"
                    Content = json (visualJson vid i v) } ]

    let private varType =
        function
        | StringVar -> "String"
        | IntegerVar -> "Integer"
        | NumberVar -> "Number"
        | BooleanVar -> "Boolean"
        | DateTimeVar -> "DateTime"
        | GuidVar -> "Guid"

    let private varValue (t: VariableType) (v: string) : JsonNode =
        match t with
        | IntegerVar -> JsonValue.Create(Int64.Parse v)
        | NumberVar -> JsonValue.Create(Double.Parse(v, Globalization.CultureInfo.InvariantCulture))
        | BooleanVar -> JsonValue.Create(Boolean.Parse v)
        | _ -> str v

    let private vlSchema (path: string) =
        str $"https://developer.microsoft.com/json-schemas/fabric/item/variableLibrary/definition/{path}/schema.json"

    let variableLibrary (v: VariableLibrary) =
        let typeOf n =
            v.Variables |> List.tryFind (fun x -> x.Name = n) |> Option.map (fun x -> x.Type) |> Option.defaultValue StringVar
        [ { Path = "variables.json"
            Content =
              json (
                  obj [ "$schema", vlSchema "variables/1.0.0"
                        "variables",
                        arr [ for x in v.Variables ->
                                  obj [ "name", str x.Name
                                        if x.Note.IsSome then "note", str x.Note.Value
                                        "type", str (varType x.Type)
                                        "value", varValue x.Type x.Value ] ] ]
              ) }
          { Path = "settings.json"
            Content =
              json (obj [ "$schema", vlSchema "settings/1.0.0"; "valueSetsOrder", arr (v.ValueSets |> List.map (fst >> str)) ]) }
          for (set, overrides) in v.ValueSets do
              { Path = $"valueSets/{Tmdl.fileName set}.json"
                Content =
                  json (
                      obj [ "$schema", vlSchema "valueSet/1.0.0"
                            "name", str set
                            "variableOverrides",
                            arr [ for (n, value) in overrides -> obj [ "name", str n; "value", varValue (typeOf n) value ] ] ]
                  ) } ]

    /// Environment definition: public libraries and Spark compute settings.
    let environment (e: SparkEnvironment) =
        let compute =
            [ "enable_native_execution_engine: false"
              $"driver_cores: {e.DriverCores}"
              $"driver_memory: {e.DriverMemory}"
              $"executor_cores: {e.ExecutorCores}"
              $"executor_memory: {e.ExecutorMemory}"
              "dynamic_executor_allocation:"
              "  enabled: true"
              $"  min_executors: {e.MinExecutors}"
              $"  max_executors: {e.MaxExecutors}"
              if not e.SparkProperties.IsEmpty then
                  "spark_conf:"
                  for (k, v) in e.SparkProperties do
                      $"  {k}: {v}"
              $"runtime_version: {e.Runtime}" ]
        [ { Path = "Setting/Sparkcompute.yml"
            Content = String.concat "\n" compute + "\n" }
          if not e.PipLibraries.IsEmpty then
              { Path = "Libraries/PublicLibraries/environment.yml"
                Content =
                  String.concat
                      "\n"
                      [ "dependencies:"
                        "  - pip:"
                        for (p, v) in e.PipLibraries do
                            if String.IsNullOrEmpty v then $"      - {p}" else $"      - {p}=={v}" ]
                  + "\n" } ]

    /// Dataflow Gen2 definition: one M section plus query metadata.
    let dataflow (d: Dataflow) =
        let mName (n: string) =
            let x = Tmdl.name n
            if x.StartsWith "'" then "#\"" + n.Replace("\"", "\"\"") + "\"" else x
        let mashup =
            [ "section Section1;"
              for (n, m) in d.Queries do
                  ""
                  "shared " + mName n + " = " + m.TrimEnd().TrimEnd(';') + ";" ]
        let meta =
            obj [ "formatVersion", str "202502"
                  "computeEngineSettings", obj []
                  "name", str d.Name
                  "queryGroups", arr []
                  "documentLocale", str "en-US"
                  "queriesMetadata",
                  obj [ for (n, _) in d.Queries ->
                            n, obj [ "queryId", str (Ids.stable $"{d.Name}/query/{n}"); "queryName", str n ] ] ]
        [ { Path = "queryMetadata.json"; Content = json meta }
          { Path = "mashup.pq"; Content = String.concat "\n" mashup + "\n" } ]

    let mirroredDatabase (ids: IdResolver) (md: MirroredDatabase) =
        let body =
            obj [ "properties",
                  obj [ "source",
                        obj [ "type", str md.SourceType
                              "typeProperties", obj [ "connection", str (ids.ConnectionId md.Connection); "database", str md.Database ] ]
                        "target",
                        obj [ "type", str "MountedRelationalDatabase"
                              "typeProperties",
                              obj [ "defaultSchema", str (defaultArg md.DefaultSchema "dbo"); "format", str "Delta" ] ]
                        if not md.Tables.IsEmpty then
                            "mountedTables",
                            arr [ for (s, t) in md.Tables ->
                                      obj [ "source", obj [ "typeProperties", obj [ "schemaName", str s; "tableName", str t ] ] ] ] ] ]
        [ { Path = "mirroring.json"; Content = json body } ]
