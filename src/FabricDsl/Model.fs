namespace FabricDsl

open System

/// Column data types supported by semantic models.
type DataType =
    | String
    | Int64
    | Double
    | Decimal
    | Boolean
    | DateTime

/// Measure expressions. Use the helpers for common aggregations or `Dax` for anything else.
type MeasureExpr =
    | Sum of column: string
    | Average of column: string
    | Min of column: string
    | Max of column: string
    | CountRows
    | DistinctCount of column: string
    | Dax of expression: string
    /// Year-to-date of another measure (needs a date table).
    | Ytd of measure: string
    /// Same period last year of another measure (needs a date table).
    | PriorYear of measure: string
    /// DIVIDE(numerator, denominator) of two measures.
    | Divide of numerator: string * denominator: string

/// Default aggregation of a column when dragged into a visual.
type Summarize =
    | SummarizeNone
    | SummarizeSum
    | SummarizeAverage
    | SummarizeCount
    | SummarizeMin
    | SummarizeMax

type Column =
    { Name: string
      DataType: DataType
      SourceColumn: string
      FormatString: string option
      IsHidden: bool
      Description: string option
      DisplayFolder: string option
      SortBy: string option
      /// DAX expression for a calculated column (import tables only).
      Expression: string option
      SummarizeBy: Summarize option }

module Column =
    let create name dataType =
        { Name = name
          DataType = dataType
          SourceColumn = name
          FormatString = None
          IsHidden = false
          Description = None
          DisplayFolder = None
          SortBy = None
          Expression = None
          SummarizeBy = None }

type Measure =
    { Name: string
      Expression: MeasureExpr
      FormatString: string option
      Description: string option
      DisplayFolder: string option }

module Measure =
    let create name expr =
        { Name = name
          Expression = expr
          FormatString = None
          Description = None
          DisplayFolder = None }

type Hierarchy = { Name: string; Levels: string list }

/// Incremental refresh: keep `RollingYears` of history, refresh the last `IncrementalDays`.
type RefreshPolicy =
    { DateColumn: string
      RollingYears: int
      IncrementalDays: int }

type Table =
    { Name: string
      /// Delta table name in the lakehouse. Defaults to the table name.
      SourceTable: string
      /// Lakehouse schema (for schema-enabled lakehouses). None for classic lakehouses.
      SourceSchema: string option
      Columns: Column list
      Measures: Measure list
      Hierarchies: Hierarchy list
      Description: string option
      /// Custom Power Query (M) source. Makes the table an import table.
      Expression: string option
      RefreshPolicy: RefreshPolicy option }

module Table =
    let create name =
        { Name = name
          SourceTable = name
          SourceSchema = None
          Columns = []
          Measures = []
          Hierarchies = []
          Description = None
          Expression = None
          RefreshPolicy = None }

type Cardinality =
    | ManyToOne
    | OneToOne

type Relationship =
    { FromTable: string
      FromColumn: string
      ToTable: string
      ToColumn: string
      Cardinality: Cardinality }

type DateTable =
    { Name: string
      FromYear: int
      ToYear: int }

/// Row- and object-level security role.
type ModelRole =
    { Name: string
      /// (table, DAX filter) pairs.
      Filters: (string * string) list
      /// (table, column) pairs hidden from members (object-level security).
      HiddenColumns: (string * string) list
      /// Entra user principal names or group names.
      Members: string list }

type CalculationGroup =
    { Name: string
      Precedence: int
      /// (item name, DAX using SELECTEDMEASURE()).
      Items: (string * string) list }

type Perspective = { Name: string; Tables: string list }

/// Captions in another culture. Keys are "Table", "Table.Column" or "Table.Measure".
type Translation =
    { Culture: string
      Captions: (string * string) list }

type StorageMode =
    | DirectLake
    | Import

type RefreshSchedule =
    { Days: DayOfWeek list
      /// "HH:mm" times.
      Times: string list
      TimeZone: string }

type SemanticModel =
    { Name: string
      /// Name of the lakehouse (declared in the same workspace) the model reads from.
      Lakehouse: string option
      Tables: Table list
      DateTable: DateTable option
      Relationships: Relationship list
      Culture: string
      StorageMode: StorageMode
      Roles: ModelRole list
      CalculationGroups: CalculationGroup list
      Perspectives: Perspective list
      Translations: Translation list
      RefreshSchedule: RefreshSchedule option
      Description: string option }

module SemanticModel =
    let create name =
        { Name = name
          Lakehouse = None
          Tables = []
          DateTable = None
          Relationships = []
          Culture = "en-US"
          StorageMode = DirectLake
          Roles = []
          CalculationGroups = []
          Perspectives = []
          Translations = []
          RefreshSchedule = None
          Description = None }

type ShortcutTarget =
    /// Another OneLake item. With no workspace, `item` is an item name in this app; otherwise both are ids.
    | OneLake of workspace: string option * item: string * path: string
    | AdlsGen2 of location: string * subpath: string * connection: string
    | AmazonS3 of location: string * subpath: string * connection: string
    | GoogleCloudStorage of location: string * subpath: string * connection: string

type Shortcut =
    { Name: string
      /// Where the shortcut lives, e.g. "Tables" or "Files/raw".
      Path: string
      Target: ShortcutTarget }

type Lakehouse =
    { Name: string
      EnableSchemas: bool
      Shortcuts: Shortcut list }

type ScheduleKind =
    | Every of minutes: int
    | Daily of times: string list
    | Weekly of days: DayOfWeek list * times: string list

type Schedule =
    { Kind: ScheduleKind
      TimeZone: string
      StartsOn: DateTime option
      EndsOn: DateTime option
      Enabled: bool }

module Schedule =
    let create kind =
        { Kind = kind
          TimeZone = "UTC"
          StartsOn = None
          EndsOn = None
          Enabled = true }

type Notebook =
    { Name: string
      /// PySpark source of the notebook (a single cell per entry).
      Cells: string list
      DefaultLakehouse: string option
      Environment: string option
      Schedules: Schedule list }

/// A Spark environment: runtime, libraries and compute.
type SparkEnvironment =
    { Name: string
      Runtime: string
      /// (package, version). Empty version means latest.
      PipLibraries: (string * string) list
      DriverCores: int
      DriverMemory: string
      ExecutorCores: int
      ExecutorMemory: string
      MinExecutors: int
      MaxExecutors: int
      SparkProperties: (string * string) list }

module SparkEnvironment =
    let create name =
        { Name = name
          Runtime = "1.3"
          PipLibraries = []
          DriverCores = 4
          DriverMemory = "28g"
          ExecutorCores = 4
          ExecutorMemory = "28g"
          MinExecutors = 1
          MaxExecutors = 2
          SparkProperties = [] }

type Activity =
    | NotebookActivity of notebook: string * parameters: (string * string) list
    | RefreshActivity of model: string
    | InvokePipelineActivity of pipeline: string
    | WaitActivity of seconds: int
    /// Raw activity JSON (name and dependsOn are filled in).
    | CustomActivity of name: string * json: string

/// A data pipeline. Activities run one after another, each on success of the previous.
type Pipeline =
    { Name: string
      Activities: Activity list
      Schedules: Schedule list }

/// Fields are "Table.Measure" or "Table.Column".
type Visual =
    | Card of measure: string
    | BarChart of measure: string * category: string
    | ColumnChart of measure: string * category: string
    | LineChart of measure: string * category: string
    | TableVisual of fields: string list
    | Slicer of column: string

type ReportPage = { Name: string; Visuals: Visual list }

type Report =
    { Name: string
      Model: string
      Pages: ReportPage list }

type VariableType =
    | StringVar
    | IntegerVar
    | NumberVar
    | BooleanVar
    | DateTimeVar
    | GuidVar

type Variable =
    { Name: string
      Type: VariableType
      Value: string
      Note: string option }

type VariableLibrary =
    { Name: string
      Variables: Variable list
      /// (value set name, [(variable, value)]).
      ValueSets: (string * (string * string) list) list }

type KqlDatabase = { Name: string; Eventhouse: string }

/// A Dataflow Gen2 with named Power Query (M) queries.
type Dataflow =
    { Name: string
      Queries: (string * string) list }

type MirroredDatabase =
    { Name: string
      /// e.g. AzureSqlDatabase, AzureSqlMI, Snowflake, AzurePostgreSql, CosmosDb.
      SourceType: string
      /// Connection id or alias declared with `connection`.
      Connection: string
      Database: string
      DefaultSchema: string option
      /// (schema, table). Empty mirrors everything.
      Tables: (string * string) list }

type PrincipalKind =
    | User
    | Group
    | ServicePrincipal

type WorkspaceRole =
    | Admin
    | Member
    | Contributor
    | Viewer

/// A role assignment. `PrincipalId` is the Entra object id of the principal.
type RoleAssignment =
    { PrincipalId: string
      Kind: PrincipalKind
      Role: WorkspaceRole }

type GitProvider =
    | GitHub of owner: string
    | AzureDevOps of organization: string * project: string

type GitConnection =
    { Provider: GitProvider
      Repository: string
      Branch: string
      Directory: string
      /// Fabric connection id (or alias) holding the Git credentials. Required for GitHub.
      Connection: string option }

type DeploymentPipelineSpec =
    { Name: string
      Stages: string list
      /// Stage this workspace is assigned to.
      Stage: string }

/// The full desired state of a Fabric workspace.
type FabricApp =
    { Workspace: string
      Description: string option
      Capacity: string option
      Roles: RoleAssignment list
      Lakehouses: Lakehouse list
      Notebooks: Notebook list
      Models: SemanticModel list
      Environments: SparkEnvironment list
      Warehouses: string list
      Eventhouses: string list
      KqlDatabases: KqlDatabase list
      Eventstreams: string list
      Dataflows: Dataflow list
      MirroredDatabases: MirroredDatabase list
      VariableLibraries: VariableLibrary list
      Pipelines: Pipeline list
      Reports: Report list
      /// Folder paths, e.g. "Bronze" or "Gold/Models".
      Folders: string list
      /// Item name -> folder path.
      ItemFolders: (string * string) list
      Tags: string list
      Domain: string option
      Git: GitConnection option
      DeploymentPipeline: DeploymentPipelineSpec option
      WorkspaceIdentity: bool
      /// Alias -> Fabric connection id.
      Connections: (string * string) list
      /// Delete items of managed types that are not declared.
      Prune: bool }

module FabricApp =
    let empty =
        { Workspace = ""
          Description = None
          Capacity = None
          Roles = []
          Lakehouses = []
          Notebooks = []
          Models = []
          Environments = []
          Warehouses = []
          Eventhouses = []
          KqlDatabases = []
          Eventstreams = []
          Dataflows = []
          MirroredDatabases = []
          VariableLibraries = []
          Pipelines = []
          Reports = []
          Folders = []
          ItemFolders = []
          Tags = []
          Domain = None
          Git = None
          DeploymentPipeline = None
          WorkspaceIdentity = false
          Connections = []
          Prune = false }

    /// Resolve a connection alias to its id (ids pass through unchanged).
    let connection (app: FabricApp) (aliasOrId: string) =
        app.Connections
        |> List.tryFind (fun (a, _) -> String.Equals(a, aliasOrId, StringComparison.OrdinalIgnoreCase))
        |> Option.map snd
        |> Option.defaultValue aliasOrId

/// Validation of the desired state before anything touches the service.
module Validate =

    let private dupes (names: string list) =
        names
        |> List.groupBy (fun n -> n.ToLowerInvariant())
        |> List.filter (fun (_, g) -> g.Length > 1)
        |> List.map (fun (_, g) -> g.Head)

    let private split (field: string) =
        match field.IndexOf '.' with
        | i when i > 0 -> Some(field.Substring(0, i), field.Substring(i + 1))
        | _ -> None

    let schedule (owner: string) (s: Schedule) =
        [ match s.Kind with
          | Every m when m < 1 -> $"'{owner}' schedule interval must be at least 1 minute."
          | Daily []
          | Weekly(_, []) -> $"'{owner}' schedule needs at least one time."
          | Weekly([], _) -> $"'{owner}' weekly schedule needs at least one day."
          | _ -> () ]

    let model (lakehouses: string list) (m: SemanticModel) : string list =
        let measureNames =
            m.Tables |> List.collect (fun t -> t.Measures |> List.map (fun x -> x.Name)) |> Set.ofList
        let columnsOf name =
            match m.Tables |> List.tryFind (fun t -> t.Name = name) with
            | Some t -> Some(t.Columns |> List.map (fun c -> c.Name))
            | None when m.DateTable |> Option.exists (fun d -> d.Name = name) ->
                Some [ "Date"; "Year"; "Month Number"; "Month"; "Quarter" ]
            | None -> None
        let isImport (t: Table) = m.StorageMode = Import || t.Expression.IsSome
        [ if String.IsNullOrWhiteSpace m.Name then
              "Semantic model name is required."
          if m.Tables.IsEmpty then
              $"Model '{m.Name}' has no tables."
          match m.Lakehouse with
          | Some lh when not (List.contains lh lakehouses) ->
              $"Model '{m.Name}' references lakehouse '{lh}' which is not declared in the workspace."
          | None when m.Tables |> List.exists (fun t -> t.Expression.IsNone) ->
              $"Model '{m.Name}' needs a source: add `directLake \"<lakehouse>\"` or `importFrom \"<lakehouse>\"`."
          | _ -> ()
          let tableNames =
              (m.Tables |> List.map (fun t -> t.Name))
              @ (m.DateTable |> Option.map (fun d -> d.Name) |> Option.toList)
              @ (m.CalculationGroups |> List.map (fun c -> c.Name))
          for d in dupes tableNames do
              $"Model '{m.Name}' has duplicate table '{d}'."
          for t in m.Tables do
              if t.Columns.IsEmpty then
                  $"Table '{t.Name}' has no columns."
              for d in dupes ((t.Columns |> List.map (fun c -> c.Name)) @ (t.Measures |> List.map (fun x -> x.Name))) do
                  $"Table '{t.Name}' has duplicate column or measure '{d}'."
              let cols = t.Columns |> List.map (fun c -> c.Name) |> Set.ofList
              for c in t.Columns do
                  match c.SortBy with
                  | Some s when not (cols.Contains s) -> $"Column '{t.Name}.{c.Name}' sorts by unknown column '{s}'."
                  | _ -> ()
                  if c.Expression.IsSome && not (isImport t) then
                      $"Calculated column '{t.Name}.{c.Name}' is not supported on a Direct Lake table; use importMode or compute it in the lakehouse."
              for h in t.Hierarchies do
                  if h.Levels.IsEmpty then $"Hierarchy '{t.Name}.{h.Name}' has no levels."
                  for l in h.Levels do
                      if not (cols.Contains l) then $"Hierarchy '{t.Name}.{h.Name}' uses unknown column '{l}'."
              match t.RefreshPolicy with
              | Some p ->
                  if not (isImport t) then
                      $"Table '{t.Name}' has incremental refresh but is Direct Lake; use importMode."
                  if not (cols.Contains p.DateColumn) then
                      $"Table '{t.Name}' incremental refresh uses unknown column '{p.DateColumn}'."
              | None -> ()
              for ms in t.Measures do
                  match ms.Expression with
                  | Sum c
                  | Average c
                  | Min c
                  | Max c
                  | DistinctCount c when not (cols.Contains c) ->
                      $"Measure '{ms.Name}' references unknown column '{t.Name}.{c}'."
                  | Ytd x
                  | PriorYear x ->
                      if m.DateTable.IsNone then
                          $"Measure '{ms.Name}' needs a date table: add `dateTable`."
                      if not (measureNames.Contains x) then
                          $"Measure '{ms.Name}' references unknown measure '{x}'."
                  | Divide(a, b) ->
                      for x in [ a; b ] do
                          if not (measureNames.Contains x) then
                              $"Measure '{ms.Name}' references unknown measure '{x}'."
                  | _ -> ()
          for r in m.Relationships do
              for (tbl, col) in [ r.FromTable, r.FromColumn; r.ToTable, r.ToColumn ] do
                  match columnsOf tbl with
                  | None -> $"Relationship references unknown table '{tbl}'."
                  | Some cs when not (List.contains col cs) -> $"Relationship references unknown column '{tbl}.{col}'."
                  | _ -> ()
          for role in m.Roles do
              for (tbl, _) in role.Filters do
                  if (columnsOf tbl).IsNone then $"Role '{role.Name}' filters unknown table '{tbl}'."
              for (tbl, col) in role.HiddenColumns do
                  match columnsOf tbl with
                  | Some cs when List.contains col cs -> ()
                  | _ -> $"Role '{role.Name}' hides unknown column '{tbl}.{col}'."
          for d in dupes (m.Roles |> List.map (fun r -> r.Name)) do
              $"Model '{m.Name}' has duplicate role '{d}'."
          for cg in m.CalculationGroups do
              if cg.Items.IsEmpty then $"Calculation group '{cg.Name}' has no items."
          for p in m.Perspectives do
              for t in p.Tables do
                  if (columnsOf t).IsNone then $"Perspective '{p.Name}' uses unknown table '{t}'."
          for tr in m.Translations do
              for (key, _) in tr.Captions do
                  let tbl, sub =
                      match split key with
                      | Some(t, s) -> t, Some s
                      | None -> key, None
                  match columnsOf tbl, sub with
                  | None, _ -> $"Translation '{tr.Culture}' uses unknown table '{tbl}'."
                  | Some cs, Some s when not (List.contains s cs || measureNames.Contains s) ->
                      $"Translation '{tr.Culture}' uses unknown field '{key}'."
                  | _ -> ()
          match m.RefreshSchedule with
          | Some s when s.Times.IsEmpty -> $"Model '{m.Name}' refresh schedule needs at least one time."
          | _ -> () ]

    let private fieldExists (m: SemanticModel) (field: string) =
        match split field with
        | None -> false
        | Some(t, f) ->
            match m.Tables |> List.tryFind (fun x -> x.Name = t) with
            | Some tbl ->
                tbl.Columns |> List.exists (fun c -> c.Name = f)
                || tbl.Measures |> List.exists (fun x -> x.Name = f)
            | None -> m.DateTable |> Option.exists (fun d -> d.Name = t)

    let report (models: SemanticModel list) (r: Report) =
        [ match models |> List.tryFind (fun m -> m.Name = r.Model) with
          | None -> $"Report '{r.Name}' references unknown semantic model '{r.Model}'."
          | Some m ->
              if r.Pages.IsEmpty then $"Report '{r.Name}' has no pages."
              for p in r.Pages do
                  for v in p.Visuals do
                      let fields =
                          match v with
                          | Card x
                          | Slicer x -> [ x ]
                          | BarChart(a, b)
                          | ColumnChart(a, b)
                          | LineChart(a, b) -> [ a; b ]
                          | TableVisual xs -> xs
                      for f in fields do
                          if not (fieldExists m f) then
                              $"Report '{r.Name}' page '{p.Name}' uses unknown field '{f}' (use Table.Field)." ]

    /// Every declared item as (Fabric type, name).
    let items (a: FabricApp) =
        [ for x in a.Lakehouses -> "Lakehouse", x.Name
          for x in a.Notebooks -> "Notebook", x.Name
          for x in a.Models -> "SemanticModel", x.Name
          for x in a.Environments -> "Environment", x.Name
          for x in a.Warehouses -> "Warehouse", x
          for x in a.Eventhouses -> "Eventhouse", x
          for x in a.KqlDatabases -> "KQLDatabase", x.Name
          for x in a.Eventstreams -> "Eventstream", x
          for x in a.Dataflows -> "Dataflow", x.Name
          for x in a.MirroredDatabases -> "MirroredDatabase", x.Name
          for x in a.VariableLibraries -> "VariableLibrary", x.Name
          for x in a.Pipelines -> "DataPipeline", x.Name
          for x in a.Reports -> "Report", x.Name ]

    let app (a: FabricApp) : string list =
        let lakehouses = a.Lakehouses |> List.map (fun l -> l.Name)
        let all = items a
        let names = all |> List.map snd |> Set.ofList
        let has (xs: string list) x = List.contains x xs
        [ if String.IsNullOrWhiteSpace a.Workspace then
              "Workspace name is required: add `workspace \"<name>\"`."
          for (t, group) in all |> List.groupBy fst do
              for d in dupes (group |> List.map snd) do
                  $"Duplicate {t} name '{d}'."
          for n in a.Notebooks do
              match n.DefaultLakehouse with
              | Some lh when not (has lakehouses lh) -> $"Notebook '{n.Name}' references unknown lakehouse '{lh}'."
              | _ -> ()
              match n.Environment with
              | Some e when not (a.Environments |> List.exists (fun x -> x.Name = e)) ->
                  $"Notebook '{n.Name}' references unknown environment '{e}'."
              | _ -> ()
              for s in n.Schedules do yield! schedule n.Name s
          for l in a.Lakehouses do
              for d in dupes (l.Shortcuts |> List.map (fun s -> s.Path + "/" + s.Name)) do
                  $"Lakehouse '{l.Name}' has duplicate shortcut '{d}'."
              for s in l.Shortcuts do
                  match s.Target with
                  | OneLake(None, item, _) when not (names.Contains item) ->
                      $"Shortcut '{l.Name}/{s.Name}' targets unknown item '{item}'."
                  | _ -> ()
          for k in a.KqlDatabases do
              if not (has a.Eventhouses k.Eventhouse) then
                  $"KQL database '{k.Name}' references unknown eventhouse '{k.Eventhouse}'."
          for p in a.Pipelines do
              if p.Activities.IsEmpty then $"Pipeline '{p.Name}' has no activities."
              for act in p.Activities do
                  match act with
                  | NotebookActivity(n, _) when not (a.Notebooks |> List.exists (fun x -> x.Name = n)) ->
                      $"Pipeline '{p.Name}' runs unknown notebook '{n}'."
                  | RefreshActivity m when not (a.Models |> List.exists (fun x -> x.Name = m)) ->
                      $"Pipeline '{p.Name}' refreshes unknown semantic model '{m}'."
                  | InvokePipelineActivity x when not (a.Pipelines |> List.exists (fun y -> y.Name = x)) ->
                      $"Pipeline '{p.Name}' invokes unknown pipeline '{x}'."
                  | InvokePipelineActivity x when x = p.Name -> $"Pipeline '{p.Name}' invokes itself."
                  | _ -> ()
              for s in p.Schedules do yield! schedule p.Name s
          for d in a.Dataflows do
              if d.Queries.IsEmpty then $"Dataflow '{d.Name}' has no queries."
          for md in a.MirroredDatabases do
              if String.IsNullOrWhiteSpace md.Connection then
                  $"Mirrored database '{md.Name}' needs a connection."
          for v in a.VariableLibraries do
              let vars = v.Variables |> List.map (fun x -> x.Name) |> Set.ofList
              for d in dupes (v.Variables |> List.map (fun x -> x.Name)) do
                  $"Variable library '{v.Name}' has duplicate variable '{d}'."
              for (set, overrides) in v.ValueSets do
                  for (n, _) in overrides do
                      if not (vars.Contains n) then
                          $"Value set '{set}' in '{v.Name}' overrides unknown variable '{n}'."
          for (item, folder) in a.ItemFolders do
              if not (names.Contains item) then $"Folder '{folder}' contains unknown item '{item}'."
          match a.DeploymentPipeline with
          | Some d when not (List.contains d.Stage d.Stages) ->
              $"Deployment pipeline '{d.Name}' has no stage '{d.Stage}'."
          | _ -> ()
          match a.Git with
          | Some { Provider = GitHub _; Connection = None } ->
              "GitHub integration needs a connection: gitHub ... with a `connection` id."
          | _ -> ()
          yield! a.Models |> List.collect (model lakehouses)
          yield! a.Reports |> List.collect (report a.Models) ]

    /// Raises with every problem listed when the app is invalid.
    let orFail (a: FabricApp) =
        match app a with
        | [] -> a
        | errs -> failwith ("Invalid Fabric app:\n  - " + String.concat "\n  - " errs)
