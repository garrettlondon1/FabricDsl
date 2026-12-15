namespace FabricDsl

open System
open System.IO
open System.Text.Json.Nodes
open System.Threading
open System.Threading.Tasks

/// What currently exists in Fabric for one app.
type ObservedState =
    { Workspace: WorkspaceInfo option
      Capacities: CapacityInfo list
      Items: ItemInfo list
      Roles: RoleAssignmentInfo list }

module ObservedState =
    let empty =
        { Workspace = None
          Capacities = []
          Items = []
          Roles = [] }

type ItemKind =
    | LakehouseItem
    | NotebookItem
    | SemanticModelItem

    member k.FabricType =
        match k with
        | LakehouseItem -> "Lakehouse"
        | NotebookItem -> "Notebook"
        | SemanticModelItem -> "SemanticModel"

type DeployStep =
    | CreateWorkspace of name: string
    | AssignCapacity of capacityName: string * capacityId: string
    | AddRole of RoleAssignment
    | CreateItem of ItemKind * name: string
    | UpdateItem of ItemKind * name: string
    | RefreshModel of name: string

    override s.ToString() =
        match s with
        | CreateWorkspace n -> $"+ workspace     {n}"
        | AssignCapacity(n, id) -> $"~ capacity      {n} ({id})"
        | AddRole r -> $"+ role          {r.Role} -> {r.Kind} {r.PrincipalId}"
        | CreateItem(k, n) -> $"+ {k.FabricType.ToLowerInvariant(),-13} {n}"
        | UpdateItem(k, n) -> $"~ {k.FabricType.ToLowerInvariant(),-13} {n} (definition)"
        | RefreshModel n -> $"↻ refresh       {n}"

type DeployPlan =
    { Workspace: string
      Steps: DeployStep list
      Warnings: string list
      Errors: string list }

    override p.ToString() =
        String.concat Environment.NewLine
            [ yield $"Plan for workspace '{p.Workspace}':"
              if p.Steps.IsEmpty then yield "  (no changes)"
              for s in p.Steps do yield "  " + string s
              for w in p.Warnings do yield "  ! " + w
              for e in p.Errors do yield "  x " + e ]

/// Per-environment settings: credentials, naming and capacity overrides.
type FabricEnvironment =
    { Name: string
      Credential: Azure.Core.TokenCredential option
      WorkspaceName: string -> string
      Capacity: string option
      ClientOptions: ClientOptions
      /// Inject a pre-built client (tests, custom HttpClient). Overrides Credential.
      Client: FabricClient option }

module FabricEnvironment =
    let create name =
        { Name = name
          Credential = None
          WorkspaceName = id
          Capacity = None
          ClientOptions = ClientOptions.defaults
          Client = None }

    /// Interactive/dev default: az login, VS, env vars, managed identity.
    let defaultCredential () =
        Azure.Identity.DefaultAzureCredential() :> Azure.Core.TokenCredential

    let withCredential c env = { env with Credential = Some c }
    let withWorkspaceSuffix (suffix: string) env = { env with WorkspaceName = fun n -> n + suffix }
    let withCapacity capacity env = { env with Capacity = Some capacity }
    let withClient client env = { env with Client = Some client }

    let client env =
        match env.Client with
        | Some c -> c
        | None ->
            let cred = env.Credential |> Option.defaultWith defaultCredential
            FabricClient.Create(cred, env.ClientOptions)

    /// Apply the environment's overrides to the declared app.
    let applyTo env (app: FabricApp) =
        { app with
            Workspace = env.WorkspaceName app.Workspace
            Capacity = env.Capacity |> Option.orElse app.Capacity }

module Deploy =

    let private sameName (a: string) (b: string) =
        String.Equals(a, b, StringComparison.OrdinalIgnoreCase)

    let private roleName (r: WorkspaceRole) = string r
    let private kindName (k: PrincipalKind) = string k

    let resolveCapacity (capacities: CapacityInfo list) (nameOrId: string) =
        capacities
        |> List.tryFind (fun c -> sameName c.Id nameOrId || sameName c.DisplayName nameOrId)

    /// Pure diff between the desired app and the observed state.
    let plan (app: FabricApp) (observed: ObservedState) : DeployPlan =
        let errors = ResizeArray(Validate.app app)
        let warnings = ResizeArray<string>()
        let steps = ResizeArray<DeployStep>()

        if observed.Workspace.IsNone then
            steps.Add(CreateWorkspace app.Workspace)

        match app.Capacity with
        | None -> warnings.Add "No capacity set: the workspace will not be able to host lakehouses or Direct Lake models."
        | Some c ->
            match resolveCapacity observed.Capacities c with
            | None -> errors.Add $"Capacity '{c}' not found or not accessible to the caller."
            | Some cap ->
                match observed.Workspace with
                | Some ws when ws.CapacityId |> Option.exists (sameName cap.Id) -> ()
                | _ -> steps.Add(AssignCapacity(cap.DisplayName, cap.Id))
                if cap.State <> "" && not (sameName cap.State "Active") then
                    warnings.Add $"Capacity '{cap.DisplayName}' is {cap.State}."

        for r in app.Roles do
            match observed.Roles |> List.tryFind (fun o -> sameName o.PrincipalId r.PrincipalId) with
            | None -> steps.Add(AddRole r)
            | Some o when not (sameName o.Role (roleName r.Role)) ->
                warnings.Add $"Principal {r.PrincipalId} already has role {o.Role}; leaving it (declared {r.Role})."
            | Some _ -> ()

        let exists (k: ItemKind) name =
            observed.Items |> List.exists (fun i -> sameName i.Type k.FabricType && sameName i.DisplayName name)

        for l in app.Lakehouses do
            if not (exists LakehouseItem l.Name) then
                steps.Add(CreateItem(LakehouseItem, l.Name))

        for n in app.Notebooks do
            steps.Add(if exists NotebookItem n.Name then UpdateItem(NotebookItem, n.Name) else CreateItem(NotebookItem, n.Name))

        for m in app.Models do
            steps.Add(
                if exists SemanticModelItem m.Name then UpdateItem(SemanticModelItem, m.Name)
                else CreateItem(SemanticModelItem, m.Name)
            )
            if m.DateTable.IsSome then
                steps.Add(RefreshModel m.Name)

        { Workspace = app.Workspace
          Steps = List.ofSeq steps
          Warnings = List.ofSeq warnings
          Errors = List.ofSeq errors }

    /// Render an item's definition parts, given the real (or placeholder) ids.
    let definitionOf (app: FabricApp) (workspaceId: string) (lakehouseId: string -> string) (kind: ItemKind) (name: string) =
        let src lh =
            { WorkspaceId = workspaceId
              LakehouseId = lakehouseId lh }
        match kind with
        | LakehouseItem -> Definitions.lakehouseMetadata (app.Lakehouses |> List.find (fun l -> l.Name = name))
        | NotebookItem ->
            let n = app.Notebooks |> List.find (fun x -> x.Name = name)
            Definitions.notebook n (n.DefaultLakehouse |> Option.map (fun lh -> lh, src lh))
        | SemanticModelItem ->
            let m = app.Models |> List.find (fun x -> x.Name = name)
            let s =
                match m.Lakehouse with
                | Some lh -> src lh
                | None -> { WorkspaceId = workspaceId; LakehouseId = "" }
            Tmdl.render s m

    let private format =
        function
        | SemanticModelItem -> Some "TMDL"
        | _ -> None

    let observe (client: FabricClient) (app: FabricApp) (ct: CancellationToken) =
        task {
            let! workspaces = client.ListWorkspaces ct
            let! capacities =
                if app.Capacity.IsSome then client.ListCapacities ct else Task.FromResult []
            match workspaces |> List.tryFind (fun w -> sameName w.DisplayName app.Workspace) with
            | None -> return { ObservedState.empty with Capacities = capacities }
            | Some ws ->
                let! items = client.ListItems(ws.Id, ct)
                let! roles = client.ListRoleAssignments(ws.Id, ct)
                return
                    { Workspace = Some ws
                      Capacities = capacities
                      Items = items
                      Roles = roles }
        }

    type ApplyResult =
        { WorkspaceId: string
          Items: Map<string, string>
          Log: string list }

    /// Execute a plan. Steps run in order; ids of created items feed later definitions.
    let apply (client: FabricClient) (app: FabricApp) (observed: ObservedState) (p: DeployPlan) (log: string -> unit) (ct: CancellationToken) =
        task {
            if not p.Errors.IsEmpty then
                failwith (string p)
            let mutable wsId = observed.Workspace |> Option.map (fun w -> w.Id) |> Option.defaultValue ""
            let mutable items =
                observed.Items |> List.map (fun i -> $"{i.Type}/{i.DisplayName}".ToLowerInvariant(), i.Id) |> Map.ofList
            let key (k: ItemKind) (n: string) = $"{k.FabricType}/{n}".ToLowerInvariant()
            let lakehouseId lh =
                match items.TryFind(key LakehouseItem lh) with
                | Some id -> id
                | None -> failwith $"Lakehouse '{lh}' has no id yet."
            let lines = ResizeArray<string>()
            let say (s: string) =
                lines.Add s
                log s
            for step in p.Steps do
                say (string step)
                match step with
                | CreateWorkspace n ->
                    let! ws = client.CreateWorkspace(n, ?description = app.Description, ct = ct)
                    wsId <- ws.Id
                | AssignCapacity(_, capId) -> do! client.AssignToCapacity(wsId, capId, ct)
                | AddRole r -> do! client.AddRoleAssignment(wsId, r.PrincipalId, kindName r.Kind, roleName r.Role, ct)
                | CreateItem(LakehouseItem, n) ->
                    let l = app.Lakehouses |> List.find (fun x -> x.Name = n)
                    let payload =
                        if l.EnableSchemas then
                            let o = JsonObject()
                            o["enableSchemas"] <- JsonValue.Create true
                            Some(o :> JsonNode)
                        else
                            None
                    let! item = client.CreateItem(wsId, "Lakehouse", n, ?creationPayload = payload, ct = ct)
                    items <- items.Add(key LakehouseItem n, item.Id)
                | CreateItem(kind, n) ->
                    let parts = definitionOf app wsId lakehouseId kind n
                    let! item = client.CreateItem(wsId, kind.FabricType, n, parts, ?format = format kind, ct = ct)
                    items <- items.Add(key kind n, item.Id)
                | UpdateItem(kind, n) ->
                    let parts = definitionOf app wsId lakehouseId kind n
                    do! client.UpdateDefinition(wsId, items[key kind n], parts, ?format = format kind, ct = ct)
                | RefreshModel n -> do! client.RefreshSemanticModel(wsId, items[key SemanticModelItem n], ct)
            return
                { WorkspaceId = wsId
                  Items = items
                  Log = List.ofSeq lines }
        }

    /// Write the app as a Fabric Git / fabric-cicd repository folder.
    /// Ids are placeholders listed in `parameter.yml` so fabric-cicd can swap them per environment.
    let exportGit (folder: string) (app: FabricApp) =
        Validate.orFail app |> ignore
        let wsId = Ids.placeholderWorkspace
        let written = ResizeArray<string>()
        let write (itemFolder: string) (part: DefinitionPart) =
            let path = Path.Combine(folder, itemFolder, part.Path.Replace('/', Path.DirectorySeparatorChar))
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, part.Content)
            written.Add path
        let emit (kind: ItemKind) (name: string) =
            let itemFolder = $"{name}.{kind.FabricType}"
            write itemFolder { Path = ".platform"; Content = Definitions.platform kind.FabricType name }
            for part in definitionOf app wsId Ids.placeholderLakehouse kind name do
                write itemFolder part
        for l in app.Lakehouses do emit LakehouseItem l.Name
        for n in app.Notebooks do emit NotebookItem n.Name
        for m in app.Models do emit SemanticModelItem m.Name
        let param =
            [ "find_replace:"
              $"  - find_value: \"{wsId}\""
              "    replace_value:"
              "      _ALL_: \"$workspace.id\""
              for l in app.Lakehouses do
                  $"  - find_value: \"{Ids.placeholderLakehouse l.Name}\""
                  "    replace_value:"
                  $"      _ALL_: \"$items.Lakehouse.{l.Name}.id\"" ]
        let paramPath = Path.Combine(folder, "parameter.yml")
        File.WriteAllText(paramPath, String.concat "\n" param + "\n")
        written.Add paramPath
        List.ofSeq written
