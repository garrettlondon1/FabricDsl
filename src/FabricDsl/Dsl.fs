namespace FabricDsl

open System

/// Lines allowed inside `table "..." { }`.
type TablePart =
    | ColumnPart of Column
    | MeasurePart of Measure
    | SourcePart of table: string
    | SchemaPart of schema: string

/// Lines allowed inside `semanticModel "..." { }`.
type ModelPart =
    | DirectLakePart of lakehouse: string
    | TablePartOf of Table
    | DateTablePart of name: string * dateColumn: string
    | DateRangePart of fromYear: int * toYear: int
    | RelationshipPart of Relationship
    | CulturePart of string

/// Lines allowed inside `notebook "..." { }`.
type NotebookPart =
    | StepPart of SparkStep
    | CellPart of code: string

/// Lines allowed inside `fabric { }`.
type AppPart =
    | WorkspacePart of string
    | DescriptionPart of string
    | CapacityPart of string
    | RolePart of RoleAssignment

/// Shared plumbing: every builder collects its lines into a list, then `Run` folds them.
type PartsBuilder() =
    member _.Zero() = []
    member _.Delay(f: unit -> 'T list) = f ()
    member _.Combine(a: 'T list, b: 'T list) = a @ b
    member _.For(xs: seq<'A>, f: 'A -> 'T list) = xs |> Seq.toList |> List.collect f

type TableBuilder(name: string) =
    inherit PartsBuilder()
    member _.Yield(p: TablePart) = [ p ]
    member _.Yield(c: Column) = [ ColumnPart c ]
    member _.Yield(m: Measure) = [ MeasurePart m ]

    member _.Run(parts: TablePart list) : Table =
        let init: Table =
            { Name = name
              SourceTable = name
              SourceSchema = None
              Columns = []
              Measures = [] }
        (init, parts)
        ||> List.fold (fun t p ->
            match p with
            | ColumnPart c -> { t with Columns = t.Columns @ [ c ] }
            | MeasurePart m -> { t with Measures = t.Measures @ [ m ] }
            | SourcePart s -> { t with SourceTable = s }
            | SchemaPart s -> { t with SourceSchema = Some s })

type SemanticModelBuilder(name: string) =
    inherit PartsBuilder()
    member _.Yield(p: ModelPart) = [ p ]
    member _.Yield(t: Table) = [ TablePartOf t ]
    member _.Yield(r: Relationship) = [ RelationshipPart r ]

    member _.Run(parts: ModelPart list) : SemanticModel =
        let pick f = parts |> List.choose f
        let tables = pick (function TablePartOf t -> Some t | _ -> None)
        let years = pick (function DateRangePart(a, b) -> Some(a, b) | _ -> None) |> List.tryLast
        let fromYear, toYear = defaultArg years (2020, 2030)
        let dates = pick (function DateTablePart(n, c) -> Some(n, c) | _ -> None) |> List.tryLast

        // "OrderDate" finds the first table with that column; "Orders.OrderDate" is explicit.
        let dateRelationship =
            dates
            |> Option.bind (fun (dateName, col) ->
                let explicitTable, column =
                    match col.IndexOf '.' with
                    | i when i > 0 -> Some(col.Substring(0, i)), col.Substring(i + 1)
                    | _ -> None, col
                let table =
                    match explicitTable with
                    | Some t -> Some t
                    | None ->
                        tables
                        |> List.tryFind (fun t -> t.Columns |> List.exists (fun c -> c.Name = column))
                        |> Option.map (fun t -> t.Name)
                table
                |> Option.map (fun t ->
                    { FromTable = t
                      FromColumn = column
                      ToTable = dateName
                      ToColumn = "Date"
                      Cardinality = ManyToOne }))

        { Name = name
          Lakehouse = pick (function DirectLakePart l -> Some l | _ -> None) |> List.tryLast
          Tables = tables
          DateTable =
            dates
            |> Option.map (fun (n, _) ->
                { Name = n
                  FromYear = fromYear
                  ToYear = toYear })
          Relationships = pick (function RelationshipPart r -> Some r | _ -> None) @ Option.toList dateRelationship
          Culture = pick (function CulturePart c -> Some c | _ -> None) |> List.tryLast |> Option.defaultValue "en-US" }

type NotebookBuilder(name: string) =
    inherit PartsBuilder()
    member _.Yield(p: NotebookPart) = [ Choice1Of2 p ]
    member _.Yield(s: SparkStep) = [ Choice1Of2(StepPart s) ]
    member _.Yield(l: Lakehouse) = [ Choice2Of2 l.Name ]

    member _.Run(parts: Choice<NotebookPart, string> list) : Notebook =
        // Consecutive Spark steps share one cell; `cell "..."` always starts its own.
        let cells = ResizeArray<string>()
        let pending = ResizeArray<SparkStep>()
        let flush () =
            if pending.Count > 0 then
                cells.Add(Spark.compile (List.ofSeq pending))
                pending.Clear()
        for p in parts do
            match p with
            | Choice1Of2(StepPart s) -> pending.Add s
            | Choice1Of2(CellPart c) ->
                flush ()
                cells.Add c
            | Choice2Of2 _ -> ()
        flush ()
        { Name = name
          Cells = List.ofSeq cells
          DefaultLakehouse = parts |> List.choose (function Choice2Of2 l -> Some l | _ -> None) |> List.tryLast }

type FabricBuilder() =
    inherit PartsBuilder()
    member _.Yield(p: AppPart) = [ Choice1Of2 p ]
    member _.Yield(l: Lakehouse) = [ Choice2Of2(Choice1Of3 l) ]
    member _.Yield(n: Notebook) = [ Choice2Of2(Choice2Of3 n) ]
    member _.Yield(m: SemanticModel) = [ Choice2Of2(Choice3Of3 m) ]

    member _.Run(parts: Choice<AppPart, Choice<Lakehouse, Notebook, SemanticModel>> list) : FabricApp =
        (FabricApp.empty, parts)
        ||> List.fold (fun a p ->
            match p with
            | Choice1Of2(WorkspacePart w) -> { a with Workspace = w }
            | Choice1Of2(DescriptionPart d) -> { a with Description = Some d }
            | Choice1Of2(CapacityPart c) -> { a with Capacity = Some c }
            | Choice1Of2(RolePart r) -> { a with Roles = a.Roles @ [ r ] }
            | Choice2Of2(Choice1Of3 l) -> { a with Lakehouses = a.Lakehouses @ [ l ] }
            | Choice2Of2(Choice2Of3 n) -> { a with Notebooks = a.Notebooks @ [ n ] }
            | Choice2Of2(Choice3Of3 m) -> { a with Models = a.Models @ [ m ] })

/// The top-level DSL. `open FabricDsl` and everything here is in scope.
[<AutoOpen>]
module Dsl =

    let private splitRef (r: string) =
        match r.IndexOf '.' with
        | i when i > 0 && i < r.Length - 1 -> r.Substring(0, i), r.Substring(i + 1)
        | _ -> invalidArg "reference" $"Expected 'Table.Column' but got '{r}'."

    // ---- fabric { } -------------------------------------------------------

    let fabric = FabricBuilder()
    let workspace name = WorkspacePart name
    let description text = DescriptionPart text
    /// Capacity display name or id.
    let capacity nameOrId = CapacityPart nameOrId

    /// Grant a workspace role. Principals are Entra object ids.
    let access role kind principalId =
        RolePart
            { PrincipalId = principalId
              Kind = kind
              Role = role }

    let admin userId = access Admin User userId
    let adminGroup groupId = access Admin Group groupId
    let adminServicePrincipal spId = access Admin ServicePrincipal spId
    let memberGroup groupId = access Member Group groupId
    let contributorGroup groupId = access Contributor Group groupId
    let viewerGroup groupId = access Viewer Group groupId

    /// Declares a lakehouse in `fabric { }`; sets the default lakehouse in `notebook { }`.
    let lakehouse name : Lakehouse = { Name = name; EnableSchemas = false }
    let lakehouseWithSchemas name : Lakehouse = { Name = name; EnableSchemas = true }
    let model (m: SemanticModel) = m

    // ---- semanticModel { } -----------------------------------------------

    let semanticModel name = SemanticModelBuilder(name)
    /// Read tables from this lakehouse in Direct Lake mode.
    let directLake lakehouseName = DirectLakePart lakehouseName
    /// Adds a calendar table related to `dateColumn` ("OrderDate" or "Orders.OrderDate").
    let dateTable name dateColumn = DateTablePart(name, dateColumn)
    let dateRange fromYear toYear = DateRangePart(fromYear, toYear)
    let culture name = CulturePart name

    /// Many-to-one relationship: `relate "Orders.CustomerId" "Customers.CustomerId"`.
    let relate fromRef toRef =
        let ft, fc = splitRef fromRef
        let tt, tc = splitRef toRef
        RelationshipPart
            { FromTable = ft
              FromColumn = fc
              ToTable = tt
              ToColumn = tc
              Cardinality = ManyToOne }

    let relateOneToOne fromRef toRef =
        match relate fromRef toRef with
        | RelationshipPart r -> RelationshipPart { r with Cardinality = OneToOne }
        | p -> p

    // ---- table { } -------------------------------------------------------

    let table name = TableBuilder(name)

    let column name dataType =
        ColumnPart
            { Name = name
              DataType = dataType
              SourceColumn = name
              FormatString = None
              IsHidden = false }

    let hiddenColumn name dataType =
        match column name dataType with
        | ColumnPart c -> ColumnPart { c with IsHidden = true }
        | p -> p

    /// Column whose lakehouse name differs from the model name.
    let columnFrom sourceColumn name dataType =
        match column name dataType with
        | ColumnPart c -> ColumnPart { c with SourceColumn = sourceColumn }
        | p -> p

    let measure name expression =
        MeasurePart
            { Name = name
              Expression = expression
              FormatString = None }

    let measureFormatted name format expression =
        MeasurePart
            { Name = name
              Expression = expression
              FormatString = Some format }

    /// Delta table to read (defaults to the table name).
    let source deltaTable = SourcePart deltaTable
    /// Lakehouse schema, for schema-enabled lakehouses.
    let schema name = SchemaPart name

    // ---- notebook { } ----------------------------------------------------

    let notebook name = NotebookBuilder(name)
    let step (s: SparkStep) = StepPart s
    /// A raw PySpark cell.
    let cell code = CellPart code
