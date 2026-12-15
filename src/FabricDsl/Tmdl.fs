namespace FabricDsl

open System
open System.Security.Cryptography
open System.Text

/// A file inside an item definition (path relative to the item root, UTF-8 text).
type DefinitionPart = { Path: string; Content: string }

/// Where a Direct Lake model reads from. Ids are GUID strings.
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

module Tmdl =

    let private simpleName = RegularExpressions.Regex("^[A-Za-z_][A-Za-z0-9_]*$")

    /// Quote a TMDL object name when it has spaces or special characters.
    let name (n: string) =
        if simpleName.IsMatch n then n else "'" + n.Replace("'", "''") + "'"

    /// DAX table reference, always quoted.
    let daxTable (t: string) = "'" + t.Replace("'", "''") + "'"
    let daxColumn (t: string) (c: string) = daxTable t + "[" + c.Replace("]", "]]") + "]"

    let dataType =
        function
        | String -> "string"
        | Int64 -> "int64"
        | Double -> "double"
        | Decimal -> "decimal"
        | Boolean -> "boolean"
        | DateTime -> "dateTime"

    let measureDax (table: string) =
        function
        | Sum c -> $"SUM({daxColumn table c})"
        | Average c -> $"AVERAGE({daxColumn table c})"
        | Min c -> $"MIN({daxColumn table c})"
        | Max c -> $"MAX({daxColumn table c})"
        | CountRows -> $"COUNTROWS({daxTable table})"
        | DistinctCount c -> $"DISTINCTCOUNT({daxColumn table c})"
        | Dax e -> e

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
        | None, Dax _ -> None

    let private tag (model: string) (path: string) = Ids.stable $"{model}/{path}"

    type private Writer() =
        let sb = StringBuilder()
        member _.Line(indent: int, text: string) =
            sb.Append('\t', indent).Append(text).Append('\n') |> ignore
        member _.Blank() = sb.Append('\n') |> ignore
        override _.ToString() = sb.ToString()

    let expressionName (lakehouse: string) = $"DirectLake - {lakehouse}"

    let database () =
        let w = Writer()
        w.Line(0, "database")
        w.Line(1, "compatibilityLevel: 1604")
        string w

    let model (m: SemanticModel) =
        let w = Writer()
        w.Line(0, "model Model")
        w.Line(1, $"culture: {m.Culture}")
        w.Line(1, "defaultPowerBIDataSourceVersion: powerBI_V3")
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
        w.Blank()
        w.Line(0, $"ref cultureInfo {m.Culture}")
        string w

    let expressions (m: SemanticModel) (source: OneLakeSource) =
        match m.Lakehouse with
        | None -> None
        | Some lh ->
            let w = Writer()
            let param n (v: string) =
                w.Line(0, $"expression {n} = \"{v}\" meta [IsParameterQuery = true, IsParameterQueryRequired = true, Type = \"Text\"]")
                w.Line(1, $"""lineageTag: {tag m.Name ("expression/" + n)}""")
                w.Blank()
            param "WorkspaceId" source.WorkspaceId
            param "LakehouseId" source.LakehouseId
            w.Line(0, $"expression {name (expressionName lh)} =")
            w.Line(2, "let")
            w.Line(2, "    Source = AzureStorage.DataLake(\"https://onelake.dfs.fabric.microsoft.com/\" & WorkspaceId & \"/\" & LakehouseId, [HierarchicalNavigation = true])")
            w.Line(2, "in")
            w.Line(2, "    Source")
            w.Line(1, $"""lineageTag: {tag m.Name ("expression/" + expressionName lh)}""")
            Some(string w)

    let table (m: SemanticModel) (t: Table) =
        let w = Writer()
        w.Line(0, $"table {name t.Name}")
        w.Line(1, $"""lineageTag: {tag m.Name ("table/" + t.Name)}""")
        let srcTag =
            match t.SourceSchema with
            | Some s -> $"[{s}].[{t.SourceTable}]"
            | None -> t.SourceTable
        w.Line(1, $"sourceLineageTag: {srcTag}")
        for ms in t.Measures do
            w.Blank()
            w.Line(1, $"measure {name ms.Name} = {measureDax t.Name ms.Expression}")
            match defaultMeasureFormat t ms with
            | Some f -> w.Line(2, $"formatString: {f}")
            | None -> ()
            w.Line(2, $"""lineageTag: {tag m.Name $"measure/{t.Name}/{ms.Name}"}""")
        for c in t.Columns do
            w.Blank()
            w.Line(1, $"column {name c.Name}")
            w.Line(2, $"dataType: {dataType c.DataType}")
            match c.FormatString with
            | Some f -> w.Line(2, $"formatString: {f}")
            | None -> ()
            if c.IsHidden then w.Line(2, "isHidden")
            w.Line(2, $"""lineageTag: {tag m.Name $"column/{t.Name}/{c.Name}"}""")
            w.Line(2, $"sourceLineageTag: {c.SourceColumn}")
            let summarize =
                match c.DataType with
                | Decimal
                | Double -> "sum"
                | _ -> "none"
            w.Line(2, $"summarizeBy: {summarize}")
            w.Line(2, $"sourceColumn: {c.SourceColumn}")
        w.Blank()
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
        let calc (col: string) (dax: string) (dt: string) (fmt: string option) =
            w.Blank()
            w.Line(1, $"column {name col} = {dax}")
            w.Line(2, $"dataType: {dt}")
            match fmt with
            | Some f -> w.Line(2, $"formatString: {f}")
            | None -> ()
            w.Line(2, $"""lineageTag: {tag m.Name $"column/{tn}/{col}"}""")
            w.Line(2, "summarizeBy: none")
        let dc = daxColumn tn "Date"
        calc "Year" $"YEAR({dc})" "int64" (Some "0")
        calc "Month Number" $"MONTH({dc})" "int64" (Some "0")
        calc "Month" $"FORMAT({dc}, \"MMM\")" "string" None
        calc "Quarter" $"\"Q\" & QUARTER({dc})" "string" None
        w.Blank()
        w.Line(1, $"partition {name tn} = calculated")
        w.Line(2, "mode: import")
        w.Line(2, $"source = CALENDAR(DATE({d.FromYear}, 1, 1), DATE({d.ToYear}, 12, 31))")
        string w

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

    let private fileName (n: string) =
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
          | None -> () ]

module Definitions =

    let itemType =
        function
        | "Lakehouse" -> "Lakehouse"
        | t -> t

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
    let notebook (n: Notebook) (lakehouse: (string * OneLakeSource) option) =
        let sb = StringBuilder()
        let line (s: string) = sb.Append(s).Append('\n') |> ignore
        line "# Fabric notebook source"
        line ""
        line "# METADATA ********************"
        line ""
        line "# META {"
        line "# META   \"kernel_info\": {"
        line "# META     \"name\": \"synapse_pyspark\""
        match lakehouse with
        | Some(name, src) ->
            line "# META   },"
            line "# META   \"dependencies\": {"
            line "# META     \"lakehouse\": {"
            line $"# META       \"default_lakehouse\": \"{src.LakehouseId}\","
            line $"# META       \"default_lakehouse_name\": \"{name}\","
            line $"# META       \"default_lakehouse_workspace_id\": \"{src.WorkspaceId}\""
            line "# META     }"
            line "# META   }"
        | None -> line "# META   }"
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

    let lakehouseMetadata (l: Lakehouse) =
        [ { Path = "lakehouse.metadata.json"
            Content = if l.EnableSchemas then "{\n  \"defaultSchema\": \"dbo\"\n}\n" else "{}\n" } ]
