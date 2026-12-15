namespace FabricDsl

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

type Column =
    { Name: string
      DataType: DataType
      SourceColumn: string
      FormatString: string option
      IsHidden: bool }

type Measure =
    { Name: string
      Expression: MeasureExpr
      FormatString: string option }

type Table =
    { Name: string
      /// Delta table name in the lakehouse. Defaults to the table name.
      SourceTable: string
      /// Lakehouse schema (for schema-enabled lakehouses). None for classic lakehouses.
      SourceSchema: string option
      Columns: Column list
      Measures: Measure list }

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

type SemanticModel =
    { Name: string
      /// Name of the lakehouse (declared in the same workspace) the model reads in Direct Lake mode.
      Lakehouse: string option
      Tables: Table list
      DateTable: DateTable option
      Relationships: Relationship list
      Culture: string }

type Lakehouse =
    { Name: string
      EnableSchemas: bool }

type Notebook =
    { Name: string
      /// PySpark source of the notebook (a single cell per entry).
      Cells: string list
      DefaultLakehouse: string option }

type PrincipalKind =
    | User
    | Group
    | ServicePrincipal

type WorkspaceRole =
    | Admin
    | Member
    | Contributor
    | Viewer

/// A role assignment. `Id` is the Entra object id of the principal.
type RoleAssignment =
    { PrincipalId: string
      Kind: PrincipalKind
      Role: WorkspaceRole }

/// The full desired state of a Fabric workspace.
type FabricApp =
    { Workspace: string
      Description: string option
      Capacity: string option
      Roles: RoleAssignment list
      Lakehouses: Lakehouse list
      Notebooks: Notebook list
      Models: SemanticModel list }

module FabricApp =
    let empty =
        { Workspace = ""
          Description = None
          Capacity = None
          Roles = []
          Lakehouses = []
          Notebooks = []
          Models = [] }

/// Validation of the desired state before anything touches the service.
module Validate =

    let private dupes (names: string list) =
        names
        |> List.groupBy (fun n -> n.ToLowerInvariant())
        |> List.filter (fun (_, g) -> g.Length > 1)
        |> List.map (fun (_, g) -> g.Head)

    let model (lakehouses: string list) (m: SemanticModel) : string list =
        [ if System.String.IsNullOrWhiteSpace m.Name then
              "Semantic model name is required."
          if m.Tables.IsEmpty then
              $"Model '{m.Name}' has no tables."
          match m.Lakehouse with
          | Some lh when not (List.contains lh lakehouses) ->
              $"Model '{m.Name}' references lakehouse '{lh}' which is not declared in the workspace."
          | None when not m.Tables.IsEmpty -> $"Model '{m.Name}' needs a source: add `directLake \"<lakehouse>\"`."
          | _ -> ()
          let tableNames =
              (m.Tables |> List.map (fun t -> t.Name))
              @ (m.DateTable |> Option.map (fun d -> d.Name) |> Option.toList)
          for d in dupes tableNames do
              $"Model '{m.Name}' has duplicate table '{d}'."
          for t in m.Tables do
              if t.Columns.IsEmpty then
                  $"Table '{t.Name}' has no columns."
              for d in dupes ((t.Columns |> List.map (fun c -> c.Name)) @ (t.Measures |> List.map (fun x -> x.Name))) do
                  $"Table '{t.Name}' has duplicate column or measure '{d}'."
              let cols = t.Columns |> List.map (fun c -> c.Name) |> Set.ofList
              for ms in t.Measures do
                  match ms.Expression with
                  | Sum c
                  | Average c
                  | Min c
                  | Max c
                  | DistinctCount c when not (cols.Contains c) ->
                      $"Measure '{ms.Name}' references unknown column '{t.Name}.{c}'."
                  | _ -> ()
          let columnsOf name =
              match m.Tables |> List.tryFind (fun t -> t.Name = name) with
              | Some t -> Some(t.Columns |> List.map (fun c -> c.Name))
              | None when m.DateTable |> Option.exists (fun d -> d.Name = name) -> Some [ "Date" ]
              | None -> None
          for r in m.Relationships do
              for (tbl, col) in [ r.FromTable, r.FromColumn; r.ToTable, r.ToColumn ] do
                  match columnsOf tbl with
                  | None -> $"Relationship references unknown table '{tbl}'."
                  | Some cs when not (List.contains col cs) -> $"Relationship references unknown column '{tbl}.{col}'."
                  | _ -> () ]

    let app (a: FabricApp) : string list =
        let lakehouses = a.Lakehouses |> List.map (fun l -> l.Name)
        [ if System.String.IsNullOrWhiteSpace a.Workspace then
              "Workspace name is required: add `workspace \"<name>\"`."
          for d in dupes (lakehouses @ (a.Notebooks |> List.map (fun n -> n.Name)) @ (a.Models |> List.map (fun m -> m.Name))) do
              $"Duplicate item name '{d}'."
          for n in a.Notebooks do
              match n.DefaultLakehouse with
              | Some lh when not (List.contains lh lakehouses) ->
                  $"Notebook '{n.Name}' references unknown lakehouse '{lh}'."
              | _ -> ()
          yield! a.Models |> List.collect (model lakehouses) ]

    /// Raises with every problem listed when the app is invalid.
    let orFail (a: FabricApp) =
        match app a with
        | [] -> a
        | errs -> failwith ("Invalid Fabric app:\n  - " + String.concat "\n  - " errs)
