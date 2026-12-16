namespace FabricDsl

open System

/// `description "..."` works in any builder that has a description.
type Described = Described of string

/// A line inside `table "..." { }`.
type TablePart = TableEdit of (Table -> Table)

/// A line inside `semanticModel "..." { }`.
type ModelPart =
    | ModelEdit of (SemanticModel -> SemanticModel)
    | DateTablePart of name: string * dateColumn: string
    | DateRangePart of fromYear: int * toYear: int

/// A line inside `notebook "..." { }`.
type NotebookPart =
    | StepPart of SparkStep
    | CellPart of code: string
    | NotebookEdit of (Notebook -> Notebook)

/// A line inside `fabric { }`.
type AppPart = AppEdit of (FabricApp -> FabricApp)

type RolePart = RoleEdit of (ModelRole -> ModelRole)
type EnvironmentPart = EnvironmentEdit of (SparkEnvironment -> SparkEnvironment)
type VariablePart = VariableEdit of (VariableLibrary -> VariableLibrary)
type DataflowPart = DataflowEdit of (Dataflow -> Dataflow)
type MirrorPart = MirrorEdit of (MirroredDatabase -> MirroredDatabase)

/// Shared plumbing: every builder collects its lines into a list, then `Run` folds them.
type PartsBuilder() =
    member _.Zero() = []
    member _.Delay(f: unit -> 'T list) = f ()
    member _.Combine(a: 'T list, b: 'T list) = a @ b
    member _.For(xs: seq<'A>, f: 'A -> 'T list) = xs |> Seq.toList |> List.collect f
    member _.YieldFrom(xs: seq<'T>) = List.ofSeq xs

/// Applies a list of edits to a starting value.
type EditBuilder<'T>(init: 'T) =
    inherit PartsBuilder()
    member _.Yield(f: 'T -> 'T) = [ f ]
    member _.Run(edits: ('T -> 'T) list) = (init, edits) ||> List.fold (fun x f -> f x)
    member _.Initial = init

type TableBuilder(name: string) =
    inherit PartsBuilder()
    member _.Yield(TableEdit f) = [ f ]
    member _.Yield(c: Column) = [ fun (t: Table) -> { t with Columns = t.Columns @ [ c ] } ]
    member _.Yield(m: Measure) = [ fun (t: Table) -> { t with Measures = t.Measures @ [ m ] } ]
    member _.Yield(h: Hierarchy) = [ fun (t: Table) -> { t with Hierarchies = t.Hierarchies @ [ h ] } ]
    member _.Yield(Described d) = [ fun (t: Table) -> { t with Description = Some d } ]
    member _.Yield(p: RefreshPolicy) = [ fun (t: Table) -> { t with RefreshPolicy = Some p } ]
    member _.Run(edits: (Table -> Table) list) : Table = (Table.create name, edits) ||> List.fold (fun t f -> f t)

type RoleBuilder(name: string) =
    inherit PartsBuilder()
    member _.Yield(RoleEdit f) = [ f ]
    member _.Run(edits: (ModelRole -> ModelRole) list) : ModelRole =
        let init: ModelRole = { Name = name; Filters = []; HiddenColumns = []; Members = [] }
        (init, edits) ||> List.fold (fun r f -> f r)

type SemanticModelBuilder(name: string) =
    inherit PartsBuilder()
    member _.Yield(p: ModelPart) = [ p ]
    member _.Yield(t: Table) = [ ModelEdit(fun m -> { m with Tables = m.Tables @ [ t ] }) ]
    member _.Yield(r: Relationship) = [ ModelEdit(fun m -> { m with Relationships = m.Relationships @ [ r ] }) ]
    member _.Yield(r: ModelRole) = [ ModelEdit(fun m -> { m with Roles = m.Roles @ [ r ] }) ]
    member _.Yield(g: CalculationGroup) = [ ModelEdit(fun m -> { m with CalculationGroups = m.CalculationGroups @ [ g ] }) ]
    member _.Yield(p: Perspective) = [ ModelEdit(fun m -> { m with Perspectives = m.Perspectives @ [ p ] }) ]
    member _.Yield(t: Translation) = [ ModelEdit(fun m -> { m with Translations = m.Translations @ [ t ] }) ]
    member _.Yield(s: RefreshSchedule) = [ ModelEdit(fun m -> { m with RefreshSchedule = Some s }) ]
    member _.Yield(Described d) = [ ModelEdit(fun m -> { m with Description = Some d }) ]

    member _.Run(parts: ModelPart list) : SemanticModel =
        let built =
            (SemanticModel.create name, parts)
            ||> List.fold (fun m p ->
                match p with
                | ModelEdit f -> f m
                | _ -> m)
        let pick f = parts |> List.choose f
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
                        built.Tables
                        |> List.tryFind (fun t -> t.Columns |> List.exists (fun c -> c.Name = column))
                        |> Option.map (fun t -> t.Name)
                table
                |> Option.map (fun t ->
                    { FromTable = t
                      FromColumn = column
                      ToTable = dateName
                      ToColumn = "Date"
                      Cardinality = ManyToOne }))

        { built with
            DateTable = dates |> Option.map (fun (n, _) -> { Name = n; FromYear = fromYear; ToYear = toYear })
            Relationships = built.Relationships @ Option.toList dateRelationship }

/// `lakehouse "Name"` is a value; `lakehouse "Name" { shortcut ... }` adds shortcuts.
type LakehouseBuilder(name: string, schemas: bool) =
    inherit PartsBuilder()
    member _.Name = name
    member _.Value: Lakehouse = { Name = name; EnableSchemas = schemas; Shortcuts = [] }
    member _.Yield(s: Shortcut) = [ s ]
    member this.Run(shortcuts: Shortcut list) : Lakehouse = { this.Value with Shortcuts = shortcuts }

type NotebookBuilder(name: string) =
    inherit PartsBuilder()
    member _.Yield(p: NotebookPart) = [ p ]
    member _.Yield(s: SparkStep) = [ StepPart s ]
    member _.Yield(l: Lakehouse) = [ NotebookEdit(fun n -> { n with DefaultLakehouse = Some l.Name }) ]
    member _.Yield(l: LakehouseBuilder) = [ NotebookEdit(fun n -> { n with DefaultLakehouse = Some l.Name }) ]
    member _.Yield(s: Schedule) = [ NotebookEdit(fun n -> { n with Schedules = n.Schedules @ [ s ] }) ]

    member _.Run(parts: NotebookPart list) : Notebook =
        // Consecutive Spark steps share one cell; `cell "..."` always starts its own.
        let cells = ResizeArray<string>()
        let pending = ResizeArray<SparkStep>()
        let flush () =
            if pending.Count > 0 then
                cells.Add(Spark.compile (List.ofSeq pending))
                pending.Clear()
        for p in parts do
            match p with
            | StepPart s -> pending.Add s
            | CellPart c ->
                flush ()
                cells.Add c
            | NotebookEdit _ -> ()
        flush ()
        let init: Notebook =
            { Name = name
              Cells = List.ofSeq cells
              DefaultLakehouse = None
              Environment = None
              Schedules = [] }
        (init, parts)
        ||> List.fold (fun n p ->
            match p with
            | NotebookEdit f -> f n
            | _ -> n)

type EnvironmentBuilder(name: string) =
    inherit PartsBuilder()
    member _.Yield(EnvironmentEdit f) = [ f ]
    member _.Run(edits: (SparkEnvironment -> SparkEnvironment) list) =
        (SparkEnvironment.create name, edits) ||> List.fold (fun e f -> f e)

type PipelineBuilder(name: string) =
    inherit PartsBuilder()
    member _.Yield(a: Activity) = [ Choice1Of2 a ]
    member _.Yield(s: Schedule) = [ Choice2Of2 s ]
    member _.Run(parts: Choice<Activity, Schedule> list) : Pipeline =
        { Name = name
          Activities = parts |> List.choose (function Choice1Of2 a -> Some a | _ -> None)
          Schedules = parts |> List.choose (function Choice2Of2 s -> Some s | _ -> None) }

type ReportBuilder(name: string, model: string) =
    inherit PartsBuilder()
    member _.Yield(p: ReportPage) = [ p ]
    member _.Run(pages: ReportPage list) : Report = { Name = name; Model = model; Pages = pages }

type VariableLibraryBuilder(name: string) =
    inherit PartsBuilder()
    member _.Yield(VariableEdit f) = [ f ]
    member _.Yield(v: Variable) = [ fun (l: VariableLibrary) -> { l with Variables = l.Variables @ [ v ] } ]
    member _.Run(edits: (VariableLibrary -> VariableLibrary) list) =
        let init: VariableLibrary = { Name = name; Variables = []; ValueSets = [] }
        (init, edits) ||> List.fold (fun l f -> f l)

type DataflowBuilder(name: string) =
    inherit PartsBuilder()
    member _.Yield(DataflowEdit f) = [ f ]
    member _.Run(edits: (Dataflow -> Dataflow) list) =
        let init: Dataflow = { Name = name; Queries = [] }
        (init, edits) ||> List.fold (fun d f -> f d)

type MirrorBuilder(name: string, sourceType: string) =
    inherit PartsBuilder()
    member _.Yield(MirrorEdit f) = [ f ]
    member _.Run(edits: (MirroredDatabase -> MirroredDatabase) list) =
        let init: MirroredDatabase =
            { Name = name
              SourceType = sourceType
              Connection = ""
              Database = ""
              DefaultSchema = None
              Tables = [] }
        (init, edits) ||> List.fold (fun d f -> f d)

type FabricBuilder() =
    inherit PartsBuilder()
    let add (f: FabricApp -> FabricApp) = [ f ]
    member _.Yield(AppEdit f) = add f
    member _.Yield(Described d) = add (fun a -> { a with Description = Some d })
    member _.Yield(l: Lakehouse) = add (fun a -> { a with Lakehouses = a.Lakehouses @ [ l ] })
    member _.Yield(l: LakehouseBuilder) = add (fun a -> { a with Lakehouses = a.Lakehouses @ [ l.Value ] })
    member _.Yield(n: Notebook) = add (fun a -> { a with Notebooks = a.Notebooks @ [ n ] })
    member _.Yield(m: SemanticModel) = add (fun a -> { a with Models = a.Models @ [ m ] })
    member _.Yield(e: SparkEnvironment) = add (fun a -> { a with Environments = a.Environments @ [ e ] })
    member _.Yield(p: Pipeline) = add (fun a -> { a with Pipelines = a.Pipelines @ [ p ] })
    member _.Yield(r: Report) = add (fun a -> { a with Reports = a.Reports @ [ r ] })
    member _.Yield(v: VariableLibrary) = add (fun a -> { a with VariableLibraries = a.VariableLibraries @ [ v ] })
    member _.Yield(d: Dataflow) = add (fun a -> { a with Dataflows = a.Dataflows @ [ d ] })
    member _.Yield(m: MirroredDatabase) = add (fun a -> { a with MirroredDatabases = a.MirroredDatabases @ [ m ] })
    member _.Yield(k: KqlDatabase) = add (fun a -> { a with KqlDatabases = a.KqlDatabases @ [ k ] })
    member _.Yield(r: RoleAssignment) = add (fun a -> { a with Roles = a.Roles @ [ r ] })
    member _.Yield(g: GitConnection) = add (fun a -> { a with Git = Some g })
    member _.Yield(d: DeploymentPipelineSpec) = add (fun a -> { a with DeploymentPipeline = Some d })
    member _.Run(edits: (FabricApp -> FabricApp) list) : FabricApp =
        (FabricApp.empty, edits) ||> List.fold (fun a f -> f a)

/// Witnesses for modifiers shared by columns and measures.
type Modifiers =
    static member Describe(c: Column, d: string) = { c with Description = Some d }
    static member Describe(m: Measure, d: string) = { m with Description = Some d }
    static member Folder(c: Column, f: string) = { c with DisplayFolder = Some f }
    static member Folder(m: Measure, f: string) = { m with DisplayFolder = Some f }
    static member Format(c: Column, f: string) = { c with FormatString = Some f }
    static member Format(m: Measure, f: string) = { m with FormatString = Some f }

/// The top-level DSL. `open FabricDsl` and everything here is in scope.
[<AutoOpen>]
module Dsl =

    let private splitRef (r: string) =
        match r.IndexOf '.' with
        | i when i > 0 && i < r.Length - 1 -> r.Substring(0, i), r.Substring(i + 1)
        | _ -> invalidArg "reference" $"Expected 'Table.Column' but got '{r}'."

    let private addOnce x xs = if List.contains x xs then xs else xs @ [ x ]

    // ---- fabric { } -------------------------------------------------------

    let fabric = FabricBuilder()
    let workspace name = AppEdit(fun a -> { a with Workspace = name })
    /// Description of the workspace, model or table it appears in.
    let description text = Described text
    /// Capacity display name or id.
    let capacity nameOrId = AppEdit(fun a -> { a with Capacity = Some nameOrId })

    /// Grant a workspace role. Principals are Entra object ids.
    let access role kind principalId : RoleAssignment =
        { PrincipalId = principalId
          Kind = kind
          Role = role }

    let admin userId = access Admin User userId
    let adminGroup groupId = access Admin Group groupId
    let adminServicePrincipal spId = access Admin ServicePrincipal spId
    let memberUser userId = access Member User userId
    let memberGroup groupId = access Member Group groupId
    let contributorUser userId = access Contributor User userId
    let contributorGroup groupId = access Contributor Group groupId
    let contributorServicePrincipal spId = access Contributor ServicePrincipal spId
    let viewerUser userId = access Viewer User userId
    let viewerGroup groupId = access Viewer Group groupId

    /// Put items in a workspace folder ("Bronze" or "Gold/Models"), creating it if needed.
    let folder path (items: string list) =
        AppEdit(fun a ->
            { a with
                Folders = addOnce path a.Folders
                ItemFolders = a.ItemFolders @ (items |> List.map (fun i -> i, path)) })

    let tag name = AppEdit(fun a -> { a with Tags = addOnce name a.Tags })
    let tags names = AppEdit(fun a -> { a with Tags = (a.Tags, names) ||> List.fold (fun t n -> addOnce n t) })
    /// Assign the workspace to a Fabric domain (by name).
    let domain name = AppEdit(fun a -> { a with Domain = Some name })
    /// Provision a managed workspace identity.
    let workspaceIdentity = AppEdit(fun a -> { a with WorkspaceIdentity = true })
    /// Alias a Fabric connection id so items can refer to it by name.
    let connection alias connectionId =
        AppEdit(fun a -> { a with Connections = a.Connections @ [ alias, connectionId ] })
    /// Delete items of managed types that are not declared.
    let prune = AppEdit(fun a -> { a with Prune = true })

    let warehouse name = AppEdit(fun a -> { a with Warehouses = a.Warehouses @ [ name ] })
    let eventhouse name = AppEdit(fun a -> { a with Eventhouses = a.Eventhouses @ [ name ] })
    let eventstream name = AppEdit(fun a -> { a with Eventstreams = a.Eventstreams @ [ name ] })
    let kqlDatabase name eventhouseName : KqlDatabase = { Name = name; Eventhouse = eventhouseName }

    // ---- Git and deployment pipelines -------------------------------------

    /// Connect the workspace to a GitHub repo. Add `gitCredentials` for the connection.
    let gitHub owner repository branch directory : GitConnection =
        { Provider = GitHub owner
          Repository = repository
          Branch = branch
          Directory = directory
          Connection = None }

    let azureDevOps organization project repository branch directory : GitConnection =
        { Provider = AzureDevOps(organization, project)
          Repository = repository
          Branch = branch
          Directory = directory
          Connection = None }

    /// Fabric connection (id or alias) holding Git credentials.
    let gitCredentials connectionAliasOrId =
        AppEdit(fun a -> { a with Git = a.Git |> Option.map (fun g -> { g with Connection = Some connectionAliasOrId }) })

    /// `deploymentPipeline "Sales" [ "Dev"; "Test"; "Prod" ] "Dev"`
    let deploymentPipeline name stages stage : DeploymentPipelineSpec =
        { Name = name
          Stages = stages
          Stage = stage }

    // ---- lakehouse ---------------------------------------------------------

    /// Declares a lakehouse in `fabric { }`; sets the default lakehouse in `notebook { }`.
    let lakehouse name = LakehouseBuilder(name, false)
    let lakehouseWithSchemas name = LakehouseBuilder(name, true)

    /// Shortcut to a table or folder in another lakehouse of this app.
    let shortcut name path sourceItem sourcePath : Shortcut =
        { Name = name; Path = path; Target = OneLake(None, sourceItem, sourcePath) }

    /// Shortcut to an item in another workspace (ids).
    let shortcutToWorkspace name path workspaceId itemId sourcePath : Shortcut =
        { Name = name; Path = path; Target = OneLake(Some workspaceId, itemId, sourcePath) }

    let adlsShortcut name path location subpath connection : Shortcut =
        { Name = name; Path = path; Target = AdlsGen2(location, subpath, connection) }

    let s3Shortcut name path location subpath connection : Shortcut =
        { Name = name; Path = path; Target = AmazonS3(location, subpath, connection) }

    let gcsShortcut name path location subpath connection : Shortcut =
        { Name = name; Path = path; Target = GoogleCloudStorage(location, subpath, connection) }

    // ---- schedules ---------------------------------------------------------

    let everyMinutes minutes = Schedule.create (Every minutes)
    let everyHours hours = Schedule.create (Every(hours * 60))
    /// `daily [ "06:00"; "18:00" ]`
    let daily times = Schedule.create (Daily times)
    /// `weekly [ DayOfWeek.Monday ] [ "06:00" ]`
    let weekly days times = Schedule.create (Weekly(days, times))
    let inTimeZone tz (s: Schedule) = { s with TimeZone = tz }
    let startingOn date (s: Schedule) = { s with StartsOn = Some date }
    let endingOn date (s: Schedule) = { s with EndsOn = Some date }
    let disabled (s: Schedule) = { s with Enabled = false }

    // ---- semanticModel { } -----------------------------------------------

    let model (m: SemanticModel) = m
    let semanticModel name = SemanticModelBuilder(name)
    /// Read tables from this lakehouse in Direct Lake mode.
    let directLake lakehouseName = ModelEdit(fun m -> { m with Lakehouse = Some lakehouseName; StorageMode = DirectLake })
    /// Import tables from this lakehouse's SQL endpoint (needs refresh).
    let importFrom lakehouseName = ModelEdit(fun m -> { m with Lakehouse = Some lakehouseName; StorageMode = Import })
    let importMode = ModelEdit(fun m -> { m with StorageMode = Import })
    /// Adds a calendar table related to `dateColumn` ("OrderDate" or "Orders.OrderDate").
    let dateTable name dateColumn = DateTablePart(name, dateColumn)
    let dateRange fromYear toYear = DateRangePart(fromYear, toYear)
    let culture name = ModelEdit(fun m -> { m with Culture = name })

    /// Many-to-one relationship: `relate "Orders.CustomerId" "Customers.CustomerId"`.
    let relate fromRef toRef : Relationship =
        let ft, fc = splitRef fromRef
        let tt, tc = splitRef toRef
        { FromTable = ft
          FromColumn = fc
          ToTable = tt
          ToColumn = tc
          Cardinality = ManyToOne }

    let relateOneToOne fromRef toRef = { relate fromRef toRef with Cardinality = OneToOne }

    /// Scheduled refresh for import models: `refreshSchedule [ DayOfWeek.Monday ] [ "06:00" ] "UTC"`.
    let refreshSchedule days times timeZone : RefreshSchedule =
        { Days = days
          Times = times
          TimeZone = timeZone }

    let dailyRefresh times =
        refreshSchedule [ for d in Enum.GetValues<DayOfWeek>() -> d ] times "UTC"

    /// Security role: `role "EU" { filter "Customers" "[Region] = \"EU\""; members [ "eu@contoso.com" ] }`.
    let role name = RoleBuilder(name)
    let filter table dax = RoleEdit(fun r -> { r with Filters = r.Filters @ [ table, dax ] })
    /// Object-level security: hide `Table.Column` from role members.
    let hideColumn columnRef =
        let t, c = splitRef columnRef
        RoleEdit(fun r -> { r with HiddenColumns = r.HiddenColumns @ [ t, c ] })
    let members principals = RoleEdit(fun r -> { r with Members = r.Members @ principals })

    /// `calculationGroup "Time" [ "YTD", "CALCULATE(SELECTEDMEASURE(), DATESYTD('Calendar'[Date]))" ]`
    let calculationGroup name items : CalculationGroup = { Name = name; Precedence = 10; Items = items }
    let perspective name tables : Perspective = { Name = name; Tables = tables }
    /// `translation "fr-FR" [ "Orders", "Commandes"; "Orders.Revenue", "Chiffre d'affaires" ]`
    let translation culture captions : Translation = { Culture = culture; Captions = captions }

    // ---- table { } -------------------------------------------------------

    let table name = TableBuilder(name)
    let column name dataType = Column.create name dataType
    let hiddenColumn name dataType = { Column.create name dataType with IsHidden = true }
    /// Column whose lakehouse name differs from the model name.
    let columnFrom sourceColumn name dataType = { Column.create name dataType with SourceColumn = sourceColumn }
    /// DAX calculated column (import tables).
    let calculatedColumn name dataType dax = { Column.create name dataType with Expression = Some dax }

    let measure name expression = Measure.create name expression
    let measureFormatted name format expression = { Measure.create name expression with FormatString = Some format }

    let hidden (c: Column) = { c with IsHidden = true }
    let sortBy otherColumn (c: Column) = { c with SortBy = Some otherColumn }
    let summarize how (c: Column) = { c with SummarizeBy = Some how }
    let inline private describeWith (_: ^W) (x: ^T) (d: string) = ((^W or ^T): (static member Describe: ^T * string -> ^T) (x, d))
    let inline private folderWith (_: ^W) (x: ^T) (d: string) = ((^W or ^T): (static member Folder: ^T * string -> ^T) (x, d))
    let inline private formatWith (_: ^W) (x: ^T) (d: string) = ((^W or ^T): (static member Format: ^T * string -> ^T) (x, d))
    /// Description of a column or measure: `measure "Revenue" (Sum "Amount") |> describedAs "Net revenue"`.
    let inline describedAs text x = describeWith Unchecked.defaultof<Modifiers> x text
    /// Display folder of a column or measure.
    let inline displayFolder path x = folderWith Unchecked.defaultof<Modifiers> x path
    /// Format string of a column or measure.
    let inline formatted format x = formatWith Unchecked.defaultof<Modifiers> x format

    /// Delta table to read (defaults to the table name).
    let source deltaTable = TableEdit(fun t -> { t with SourceTable = deltaTable })
    /// Lakehouse schema, for schema-enabled lakehouses.
    let schema name = TableEdit(fun t -> { t with SourceSchema = Some name })
    /// Custom Power Query (M) source. Makes the table an import table.
    let powerQuery m = TableEdit(fun t -> { t with Expression = Some m })
    let hierarchy name levels : Hierarchy = { Name = name; Levels = levels }
    /// Keep `rollingYears` of history and refresh the last `incrementalDays`.
    let incrementalRefresh dateColumn rollingYears incrementalDays : RefreshPolicy =
        { DateColumn = dateColumn
          RollingYears = rollingYears
          IncrementalDays = incrementalDays }

    // ---- notebook { } ----------------------------------------------------

    let notebook name = NotebookBuilder(name)
    let step (s: SparkStep) = StepPart s
    /// A raw PySpark cell.
    let cell code = CellPart code
    /// Attach a Spark environment declared in the app.
    let useEnvironment name = NotebookEdit(fun n -> { n with Environment = Some name })

    // ---- environment { } -------------------------------------------------

    let environment name = EnvironmentBuilder(name)
    let runtime version = EnvironmentEdit(fun e -> { e with Runtime = version })
    /// `pip "pandas" "2.2.2"`; pass "" for latest.
    let pip package version = EnvironmentEdit(fun e -> { e with PipLibraries = e.PipLibraries @ [ package, version ] })
    let executors minimum maximum = EnvironmentEdit(fun e -> { e with MinExecutors = minimum; MaxExecutors = maximum })
    let driver cores memory = EnvironmentEdit(fun e -> { e with DriverCores = cores; DriverMemory = memory })
    let executor cores memory = EnvironmentEdit(fun e -> { e with ExecutorCores = cores; ExecutorMemory = memory })
    let sparkProperty key value = EnvironmentEdit(fun e -> { e with SparkProperties = e.SparkProperties @ [ key, value ] })

    // ---- pipeline { } ----------------------------------------------------

    let pipeline name = PipelineBuilder(name)
    let runNotebook name = NotebookActivity(name, [])
    let runNotebookWith name parameters = NotebookActivity(name, parameters)
    let refreshModel name = RefreshActivity name
    let invokePipeline name = InvokePipelineActivity name
    let waitSeconds seconds = WaitActivity seconds
    let customActivity name json = CustomActivity(name, json)

    // ---- report { } ------------------------------------------------------

    /// `report "Sales Report" "Sales" { page "Overview" [ card "Orders.Revenue" ] }`
    let report name modelName = ReportBuilder(name, modelName)
    let page name visuals : ReportPage = { Name = name; Visuals = visuals }
    let card measure = Card measure
    let barChart measure category = BarChart(measure, category)
    let columnChart measure category = ColumnChart(measure, category)
    let lineChart measure category = LineChart(measure, category)
    let tableOf fields = TableVisual fields
    let slicer column = Slicer column

    // ---- variables { } ---------------------------------------------------

    let variables name = VariableLibraryBuilder(name)
    let variable name varType value : Variable = { Name = name; Type = varType; Value = value; Note = None }
    let stringVar name value = variable name StringVar value
    /// Alternative values for an environment: `valueSet "Prod" [ "Server", "prod.sql" ]`.
    let valueSet name overrides = VariableEdit(fun l -> { l with ValueSets = l.ValueSets @ [ name, overrides ] })

    // ---- dataflow { } ----------------------------------------------------

    let dataflow name = DataflowBuilder(name)
    let query name m = DataflowEdit(fun d -> { d with Queries = d.Queries @ [ name, m ] })

    // ---- mirroredDatabase { } --------------------------------------------

    /// `mirroredDatabase "Erp" "AzureSqlDatabase" { fromConnection "erp-sql"; database "erp" }`
    let mirroredDatabase name sourceType = MirrorBuilder(name, sourceType)
    let fromConnection aliasOrId = MirrorEdit(fun m -> { m with Connection = aliasOrId })
    let database name = MirrorEdit(fun m -> { m with Database = name })
    let defaultSchema name = MirrorEdit(fun m -> { m with DefaultSchema = Some name })
    let mirrorTable schemaName tableName = MirrorEdit(fun m -> { m with Tables = m.Tables @ [ schemaName, tableName ] })
