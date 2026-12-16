namespace FabricDsl

open System
open System.Collections.Generic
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
    | EnvironmentItem
    | WarehouseItem
    | EventhouseItem
    | KqlDatabaseItem
    | EventstreamItem
    | DataflowItem
    | MirroredDatabaseItem
    | VariableLibraryItem
    | DataPipelineItem
    | ReportItem

    member k.FabricType =
        match k with
        | LakehouseItem -> "Lakehouse"
        | NotebookItem -> "Notebook"
        | SemanticModelItem -> "SemanticModel"
        | EnvironmentItem -> "Environment"
        | WarehouseItem -> "Warehouse"
        | EventhouseItem -> "Eventhouse"
        | KqlDatabaseItem -> "KQLDatabase"
        | EventstreamItem -> "Eventstream"
        | DataflowItem -> "Dataflow"
        | MirroredDatabaseItem -> "MirroredDatabase"
        | VariableLibraryItem -> "VariableLibrary"
        | DataPipelineItem -> "DataPipeline"
        | ReportItem -> "Report"

    /// Items with no definition: created once, never updated.
    member k.CreateOnly =
        match k with
        | LakehouseItem | WarehouseItem | EventhouseItem | KqlDatabaseItem | EventstreamItem -> true
        | _ -> false

module ItemKind =
    let all =
        [ LakehouseItem; EnvironmentItem; WarehouseItem; EventhouseItem; KqlDatabaseItem; EventstreamItem
          DataflowItem; MirroredDatabaseItem; VariableLibraryItem; NotebookItem; SemanticModelItem
          DataPipelineItem; ReportItem ]

    let ofType (t: string) =
        all |> List.tryFind (fun k -> String.Equals(k.FabricType, t, StringComparison.OrdinalIgnoreCase))

type DeployStep =
    | CreateWorkspace of name: string
    | AssignCapacity of capacityName: string * capacityId: string
    | AddRole of RoleAssignment
    | ProvisionIdentity
    | AssignDomain of domain: string
    | CreateFolder of path: string
    | CreateItem of ItemKind * name: string
    | UpdateItem of ItemKind * name: string
    | CreateShortcut of lakehouse: string * Shortcut
    | PublishEnvironment of name: string
    | StartMirroring of name: string
    | RefreshModel of name: string
    | SetRefreshSchedule of model: string * RefreshSchedule
    | SetSchedule of ItemKind * name: string * Schedule
    | MoveToFolder of ItemKind * name: string * folder: string
    | ApplyTags of tags: string list
    | ConnectGit of GitConnection
    | AssignDeploymentPipeline of DeploymentPipelineSpec
    | DeleteItem of itemType: string * name: string

    override s.ToString() =
        let kindName (k: ItemKind) = k.FabricType.ToLowerInvariant()
        match s with
        | CreateWorkspace n -> $"+ workspace     {n}"
        | AssignCapacity(n, id) -> $"~ capacity      {n} ({id})"
        | AddRole r -> $"+ role          {r.Role} -> {r.Kind} {r.PrincipalId}"
        | ProvisionIdentity -> "+ identity      workspace identity"
        | AssignDomain d -> $"~ domain        {d}"
        | CreateFolder p -> $"+ folder        {p}"
        | CreateItem(k, n) -> $"+ {kindName k,-13} {n}"
        | UpdateItem(k, n) -> $"~ {kindName k,-13} {n} (definition)"
        | CreateShortcut(lh, sc) -> $"+ shortcut      {lh}/{sc.Path}/{sc.Name}"
        | PublishEnvironment n -> $"↑ publish       {n}"
        | StartMirroring n -> $"▶ mirroring     {n}"
        | RefreshModel n -> $"↻ refresh       {n}"
        | SetRefreshSchedule(n, r) ->
            let days = r.Days |> List.map string |> String.concat ","
            let times = String.concat "," r.Times
            $"~ refresh plan  {n} ({days} {times} {r.TimeZone})"
        | SetSchedule(k, n, sc) ->
            let what =
                match sc.Kind with
                | Every m -> $"every {m} min"
                | Daily ts -> "daily " + String.concat "," ts
                | Weekly(ds, ts) -> (ds |> List.map string |> String.concat ",") + " " + String.concat "," ts
            $"~ schedule      {kindName k} {n} ({what})"
        | MoveToFolder(k, n, f) -> $"~ move          {kindName k} {n} -> {f}"
        | ApplyTags ts -> "~ tags          " + String.concat ", " ts
        | ConnectGit g ->
            let where =
                match g.Provider with
                | GitHub o -> $"github {o}/{g.Repository}"
                | AzureDevOps(org, proj) -> $"ado {org}/{proj}/{g.Repository}"
            $"~ git           {where}@{g.Branch}:{g.Directory}"
        | AssignDeploymentPipeline d -> $"~ pipeline      {d.Name} [{d.Stage}]"
        | DeleteItem(t, n) -> $"- {t.ToLowerInvariant(),-13} {n}"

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

    let private str (s: string) = JsonValue.Create s :> JsonNode
    let private obj (props: (string * JsonNode) list) =
        let o = JsonObject()
        for (k, v) in props do
            o[k] <- v
        o :> JsonNode
    let private strs (xs: string seq) =
        JsonArray(xs |> Seq.map str |> Array.ofSeq) :> JsonNode

    let resolveCapacity (capacities: CapacityInfo list) (nameOrId: string) =
        capacities
        |> List.tryFind (fun c -> sameName c.Id nameOrId || sameName c.DisplayName nameOrId)

    /// Every declared item, in creation order (dependencies first).
    let declaredItems (app: FabricApp) =
        [ for l in app.Lakehouses -> LakehouseItem, l.Name
          for e in app.Environments -> EnvironmentItem, e.Name
          for w in app.Warehouses -> WarehouseItem, w
          for e in app.Eventhouses -> EventhouseItem, e
          for k in app.KqlDatabases -> KqlDatabaseItem, k.Name
          for e in app.Eventstreams -> EventstreamItem, e
          for d in app.Dataflows -> DataflowItem, d.Name
          for m in app.MirroredDatabases -> MirroredDatabaseItem, m.Name
          for v in app.VariableLibraries -> VariableLibraryItem, v.Name
          for n in app.Notebooks -> NotebookItem, n.Name
          for m in app.Models -> SemanticModelItem, m.Name
          for p in app.Pipelines -> DataPipelineItem, p.Name
          for r in app.Reports -> ReportItem, r.Name ]

    /// Job type used by the Fabric job scheduler for an item kind.
    let jobType =
        function
        | NotebookItem -> "RunNotebook"
        | DataPipelineItem -> "Pipeline"
        | k -> failwith $"{k.FabricType} items cannot be scheduled."

    /// Body of a job scheduler "create schedule" request.
    let scheduleJson (now: DateTime) (s: Schedule) =
        let start = s.StartsOn |> Option.defaultValue now.Date
        let finish = s.EndsOn |> Option.defaultValue (start.AddYears 5)
        let iso (d: DateTime) = d.ToString("yyyy-MM-ddTHH:mm:ss")
        let shape =
            match s.Kind with
            | Every m -> [ "type", str "Cron"; "interval", (JsonValue.Create m :> JsonNode) ]
            | Daily ts -> [ "type", str "Daily"; "times", strs ts ]
            | Weekly(ds, ts) -> [ "type", str "Weekly"; "weekdays", strs (ds |> List.map string); "times", strs ts ]
        obj
            [ "enabled", (JsonValue.Create s.Enabled :> JsonNode)
              "configuration",
              obj (
                  [ "startDateTime", str (iso start)
                    "endDateTime", str (iso finish)
                    "localTimeZoneId", str s.TimeZone ]
                  @ shape
              ) ]

    let private scheduleSignature (node: JsonNode) =
        let cfg = if isNull node then null else node["configuration"]
        if isNull cfg then ""
        else
            [ "type"; "interval"; "times"; "weekdays" ]
            |> List.map (fun k -> let v = cfg[k] in if isNull v then "" else v.ToJsonString())
            |> String.concat "|"

    /// Git provider details and credentials for the connect call.
    let gitJson (app: FabricApp) (g: GitConnection) =
        let common =
            [ "repositoryName", str g.Repository
              "branchName", str g.Branch
              "directoryName", str g.Directory ]
        let details =
            match g.Provider with
            | GitHub owner -> obj ([ "gitProviderType", str "GitHub"; "ownerName", str owner ] @ common)
            | AzureDevOps(org, proj) ->
                obj ([ "gitProviderType", str "AzureDevOps"; "organizationName", str org; "projectName", str proj ] @ common)
        let credentials =
            g.Connection
            |> Option.map (fun c ->
                obj [ "source", str "ConfiguredConnection"; "connectionId", str (FabricApp.connection app c) ])
        details, credentials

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

        if app.WorkspaceIdentity then steps.Add ProvisionIdentity
        app.Domain |> Option.iter (AssignDomain >> steps.Add)
        for f in app.Folders do
            steps.Add(CreateFolder f)

        let exists (k: ItemKind) name =
            observed.Items |> List.exists (fun i -> sameName i.Type k.FabricType && sameName i.DisplayName name)

        let declared = declaredItems app
        for (kind, name) in declared do
            let ex = exists kind name
            if not ex then steps.Add(CreateItem(kind, name))
            elif not kind.CreateOnly then steps.Add(UpdateItem(kind, name))
            match kind with
            | EnvironmentItem -> steps.Add(PublishEnvironment name)
            | MirroredDatabaseItem when not ex -> steps.Add(StartMirroring name)
            | SemanticModelItem ->
                let m = app.Models |> List.find (fun x -> x.Name = name)
                if Tmdl.needsRefresh m then steps.Add(RefreshModel name)
                m.RefreshSchedule |> Option.iter (fun r -> steps.Add(SetRefreshSchedule(name, r)))
            | _ -> ()
            // Shortcuts go after the last lakehouse, so OneLake targets in this app exist.
            if kind = LakehouseItem && name = (List.last app.Lakehouses).Name then
                for l in app.Lakehouses do
                    for s in l.Shortcuts do
                        steps.Add(CreateShortcut(l.Name, s))

        for n in app.Notebooks do
            for s in n.Schedules do
                steps.Add(SetSchedule(NotebookItem, n.Name, s))
        for p in app.Pipelines do
            for s in p.Schedules do
                steps.Add(SetSchedule(DataPipelineItem, p.Name, s))

        for (item, folder) in app.ItemFolders do
            match declared |> List.tryFind (fun (_, n) -> sameName n item) with
            | Some(k, n) -> steps.Add(MoveToFolder(k, n, folder))
            | None -> errors.Add $"Folder assignment for unknown item '{item}'."

        if not app.Tags.IsEmpty then steps.Add(ApplyTags app.Tags)
        app.Git |> Option.iter (ConnectGit >> steps.Add)
        app.DeploymentPipeline |> Option.iter (AssignDeploymentPipeline >> steps.Add)

        if app.Prune then
            let managed = ItemKind.all |> List.map (fun k -> k.FabricType)
            let storageNames = (app.Lakehouses |> List.map (fun l -> l.Name)) @ app.Warehouses
            for i in observed.Items do
                let isManaged = managed |> List.exists (sameName i.Type)
                let isDeclared = declared |> List.exists (fun (k, n) -> sameName k.FabricType i.Type && sameName n i.DisplayName)
                // Legacy default semantic models share their lakehouse/warehouse name; never prune them.
                let isDefaultModel = sameName i.Type "SemanticModel" && storageNames |> List.exists (sameName i.DisplayName)
                if isManaged && not isDeclared && not isDefaultModel then
                    steps.Add(DeleteItem(i.Type, i.DisplayName))
                    warnings.Add $"Prune will delete {i.Type} '{i.DisplayName}'."

        { Workspace = app.Workspace
          Steps = List.ofSeq steps
          Warnings = List.ofSeq warnings
          Errors = List.ofSeq errors }

    /// Render an item's definition parts. `forGit` selects Git-folder flavours
    /// (shortcuts inside the lakehouse definition, reports bound by relative path).
    let definitionOf (app: FabricApp) (ids: IdResolver) (forGit: bool) (kind: ItemKind) (name: string) : DefinitionPart list =
        let src lh =
            { WorkspaceId = ids.WorkspaceId
              LakehouseId = ids.ItemId "Lakehouse" lh }
        let find xs (f: 'a -> string) = xs |> List.find (fun x -> f x = name)
        match kind with
        | LakehouseItem ->
            let l = find app.Lakehouses (fun l -> l.Name)
            if forGit then Definitions.lakehouseGit ids l else Definitions.lakehouseMetadata l
        | NotebookItem ->
            let n = find app.Notebooks (fun n -> n.Name)
            Definitions.notebookWith
                n
                (n.DefaultLakehouse |> Option.map (fun lh -> lh, src lh))
                (n.Environment |> Option.map (fun e -> ids.ItemId "Environment" e, ids.WorkspaceId))
        | SemanticModelItem ->
            let m = find app.Models (fun m -> m.Name)
            let s =
                match m.Lakehouse with
                | Some lh -> src lh
                | None -> { WorkspaceId = ids.WorkspaceId; LakehouseId = "" }
            Tmdl.render s m
        | EnvironmentItem -> Definitions.environment (find app.Environments (fun e -> e.Name))
        | DataflowItem -> Definitions.dataflow (find app.Dataflows (fun d -> d.Name))
        | MirroredDatabaseItem -> Definitions.mirroredDatabase ids (find app.MirroredDatabases (fun m -> m.Name))
        | VariableLibraryItem -> Definitions.variableLibrary (find app.VariableLibraries (fun v -> v.Name))
        | DataPipelineItem -> Definitions.pipeline ids (find app.Pipelines (fun p -> p.Name))
        | ReportItem ->
            let r = find app.Reports (fun r -> r.Name)
            let m = app.Models |> List.find (fun m -> m.Name = r.Model)
            let modelRef = if forGit then Choice2Of2 $"../{m.Name}.SemanticModel" else Choice1Of2(ids.ItemId "SemanticModel" m.Name)
            Definitions.report m modelRef r
        | WarehouseItem | EventhouseItem | KqlDatabaseItem | EventstreamItem -> []

    let private format =
        function
        | SemanticModelItem -> Some "TMDL"
        | ReportItem -> Some "PBIR"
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

    let private itemKey (t: string) (n: string) = $"{t}/{n}".ToLowerInvariant()

    /// Execute a plan. Steps run in order; ids of created items feed later definitions.
    let apply (client: FabricClient) (app: FabricApp) (observed: ObservedState) (p: DeployPlan) (log: string -> unit) (ct: CancellationToken) =
        task {
            if not p.Errors.IsEmpty then
                failwith (string p)
            let wsId = ref (observed.Workspace |> Option.map (fun w -> w.Id) |> Option.defaultValue "")
            let items = Dictionary<string, string>()
            for i in observed.Items do
                items[itemKey i.Type i.DisplayName] <- i.Id
            let idOf (t: string) (n: string) =
                match items.TryGetValue(itemKey t n) with
                | true, id -> id
                | _ -> failwith $"{t} '{n}' has no id yet."
            let ids () =
                { WorkspaceId = wsId.Value
                  ItemId = idOf
                  ConnectionId = FabricApp.connection app }
            let folders = Dictionary<string, string>(StringComparer.OrdinalIgnoreCase)
            let foldersLoaded = ref false
            let lines = ResizeArray<string>()
            let say (s: string) =
                lines.Add s
                log s

            let folderPaths (existing: (string * string * string option) list) =
                let byId = existing |> List.map (fun (id, n, parent) -> id, (n, parent)) |> dict
                let rec fullPath id =
                    let n, parent = byId[id]
                    match parent with
                    | Some pid when byId.ContainsKey pid -> fullPath pid + "/" + n
                    | _ -> n
                existing |> List.map (fun (id, _, _) -> fullPath id, id)
            let loadFolders () =
                task {
                    if not foldersLoaded.Value then
                        let! existing = client.ListFolders(wsId.Value, ct)
                        for (path, id) in folderPaths existing do
                            folders[path] <- id
                        foldersLoaded.Value <- true
                }
            let createFolder (seg: string) (parent: string option) : Task<string> =
                match parent with
                | Some pid -> client.CreateFolder(wsId.Value, seg, parentFolderId = pid, ct = ct)
                | None -> client.CreateFolder(wsId.Value, seg, ct = ct)
            let rec walk (segs: string list) (soFar: string) (parent: string option) : Task<string option> =
                match segs with
                | [] -> Task.FromResult parent
                | seg :: rest ->
                    let path = if soFar = "" then seg else soFar + "/" + seg
                    match folders.TryGetValue path with
                    | true, id -> walk rest path (Some id)
                    | _ ->
                        task {
                            let! id = createFolder seg parent
                            folders[path] <- id
                            return! walk rest path (Some id)
                        }
            let ensureFolder (path: string) =
                task {
                    do! loadFolders ()
                    let! r = walk (path.Split('/', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray) "" None
                    return r.Value
                }

            for step in p.Steps do
                say (string step)
                match step with
                | CreateWorkspace n ->
                    let! ws = client.CreateWorkspace(n, ?description = app.Description, ct = ct)
                    wsId.Value <- ws.Id
                | AssignCapacity(_, capId) -> do! client.AssignToCapacity(wsId.Value, capId, ct)
                | AddRole r -> do! client.AddRoleAssignment(wsId.Value, r.PrincipalId, kindName r.Kind, roleName r.Role, ct)
                | ProvisionIdentity ->
                    try
                        do! client.ProvisionIdentity(wsId.Value, ct)
                    with e ->
                        say $"  ! identity not provisioned ({e.Message.Split('\n')[0]}); it may already exist."
                | AssignDomain d ->
                    let! domains = client.ListDomains ct
                    match domains |> List.tryFind (fun (id, n) -> sameName id d || sameName n d) with
                    | Some(id, _) -> do! client.AssignDomain(id, [ wsId.Value ], ct)
                    | None -> failwith $"Domain '{d}' not found."
                | CreateFolder path ->
                    let! _ = ensureFolder path
                    ()
                | CreateItem(LakehouseItem, n) ->
                    let l = app.Lakehouses |> List.find (fun x -> x.Name = n)
                    let payload = if l.EnableSchemas then Some(obj [ "enableSchemas", JsonValue.Create true ]) else None
                    let! item = client.CreateItem(wsId.Value, "Lakehouse", n, ?creationPayload = payload, ct = ct)
                    items[itemKey "Lakehouse" n] <- item.Id
                | CreateItem(KqlDatabaseItem, n) ->
                    let k = app.KqlDatabases |> List.find (fun x -> x.Name = n)
                    let payload =
                        obj [ "databaseType", str "ReadWrite"
                              "parentEventhouseItemId", str (idOf "Eventhouse" k.Eventhouse) ]
                    let! item = client.CreateItem(wsId.Value, "KQLDatabase", n, creationPayload = payload, ct = ct)
                    items[itemKey "KQLDatabase" n] <- item.Id
                | CreateItem(kind, n) when kind.CreateOnly ->
                    let! item = client.CreateItem(wsId.Value, kind.FabricType, n, ct = ct)
                    items[itemKey kind.FabricType n] <- item.Id
                | CreateItem(kind, n) ->
                    let parts = definitionOf app (ids ()) false kind n
                    let! item = client.CreateItem(wsId.Value, kind.FabricType, n, parts, ?format = format kind, ct = ct)
                    items[itemKey kind.FabricType n] <- item.Id
                | UpdateItem(kind, n) ->
                    let parts = definitionOf app (ids ()) false kind n
                    do! client.UpdateDefinition(wsId.Value, idOf kind.FabricType n, parts, ?format = format kind, ct = ct)
                | CreateShortcut(lh, s) ->
                    do! client.CreateShortcut(wsId.Value, idOf "Lakehouse" lh, Definitions.shortcutJson (ids ()) false s, ct)
                | PublishEnvironment n -> do! client.PublishEnvironment(wsId.Value, idOf "Environment" n, ct)
                | StartMirroring n -> do! client.StartMirroring(wsId.Value, idOf "MirroredDatabase" n, ct)
                | RefreshModel n -> do! client.RefreshSemanticModel(wsId.Value, idOf "SemanticModel" n, ct)
                | SetRefreshSchedule(n, r) ->
                    do! client.SetRefreshSchedule(wsId.Value, idOf "SemanticModel" n, r.Days |> List.map string, r.Times, r.TimeZone, ct)
                | SetSchedule(kind, n, s) ->
                    let itemId = idOf kind.FabricType n
                    let body = scheduleJson DateTime.UtcNow s
                    let! existing = client.ListSchedules(wsId.Value, itemId, jobType kind, ct)
                    if existing |> List.exists (fun e -> scheduleSignature e = scheduleSignature body) then
                        say "  (already scheduled)"
                    else
                        do! client.CreateSchedule(wsId.Value, itemId, jobType kind, body, ct)
                | MoveToFolder(kind, n, folder) ->
                    let! folderId = ensureFolder folder
                    do! client.MoveItem(wsId.Value, idOf kind.FabricType n, folderId, ct)
                | ApplyTags tags ->
                    let! known = client.ListTags ct
                    let missing = tags |> List.filter (fun t -> not (known |> List.exists (fun (_, n) -> sameName n t)))
                    if not missing.IsEmpty then do! client.CreateTags(missing, ct)
                    let! known = if missing.IsEmpty then Task.FromResult known else client.ListTags ct
                    let tagIds = tags |> List.choose (fun t -> known |> List.tryFind (fun (_, n) -> sameName n t) |> Option.map fst)
                    for (kind, n) in declaredItems app do
                        do! client.ApplyTags(wsId.Value, idOf kind.FabricType n, tagIds, ct)
                | ConnectGit g ->
                    let! state = client.GitConnectionState(wsId.Value, ct)
                    if state = "NotConnected" then
                        let details, credentials = gitJson app g
                        do! client.GitConnect(wsId.Value, details, ?credentials = credentials, ct = ct)
                    if state <> "ConnectedAndInitialized" then
                        let! (action, head, remote) = client.GitInitialize(wsId.Value, true, ct)
                        match action, remote with
                        | "UpdateFromGit", Some hash -> do! client.GitUpdateFromRemote(wsId.Value, head, hash, ct)
                        | "CommitToGit", _ -> do! client.GitCommitAll(wsId.Value, "Initial commit from FabricDsl", ?workspaceHead = head, ct = ct)
                        | _ -> ()
                | AssignDeploymentPipeline d ->
                    let! pipelines = client.ListDeploymentPipelines ct
                    let! pid =
                        match pipelines |> List.tryFind (fun (_, n) -> sameName n d.Name) with
                        | Some(id, _) -> Task.FromResult id
                        | None -> client.CreateDeploymentPipeline(d.Name, d.Stages, ct)
                    let! stages = client.ListStages(pid, ct)
                    match stages |> List.tryFind (fun (_, n, _, _) -> sameName n d.Stage) with
                    | None -> failwith $"Stage '{d.Stage}' not found in deployment pipeline '{d.Name}'."
                    | Some(_, _, _, Some w) when sameName w wsId.Value -> say "  (already assigned)"
                    | Some(_, _, _, Some w) -> say $"  ! stage '{d.Stage}' already holds workspace {w}; leaving it."
                    | Some(sid, _, _, None) -> do! client.AssignStageWorkspace(pid, sid, wsId.Value, ct)
                | DeleteItem(t, n) ->
                    do! client.DeleteItem(wsId.Value, idOf t n, ct)
                    items.Remove(itemKey t n) |> ignore
            return
                { WorkspaceId = wsId.Value
                  Items = items |> Seq.map (fun kv -> kv.Key, kv.Value) |> Map.ofSeq
                  Log = List.ofSeq lines }
        }

    /// Deploy the content of one deployment-pipeline stage to the next stage.
    let promote (client: FabricClient) (pipelineName: string) (fromStage: string) (note: string option) (ct: CancellationToken) =
        task {
            let! pipelines = client.ListDeploymentPipelines ct
            let pid =
                match pipelines |> List.tryFind (fun (_, n) -> sameName n pipelineName) with
                | Some(id, _) -> id
                | None -> failwith $"Deployment pipeline '{pipelineName}' not found."
            let! stages = client.ListStages(pid, ct)
            let i =
                match stages |> List.tryFindIndex (fun (_, n, _, _) -> sameName n fromStage) with
                | None -> failwith $"Stage '{fromStage}' not found."
                | Some i when i = stages.Length - 1 -> failwith $"Stage '{fromStage}' is the last stage."
                | Some i -> i
            let (src, _, _, _) = stages[i]
            let (tgt, tgtName, _, _) = stages[i + 1]
            do! client.DeployStage(pid, src, tgt, ?note = note, ct = ct)
            return tgtName
        }

    /// Write the app as a Fabric Git / fabric-cicd repository folder.
    /// Ids are placeholders listed in `parameter.yml` so fabric-cicd can swap them per environment.
    let exportGit (folder: string) (app: FabricApp) =
        Validate.orFail app |> ignore
        let ids =
            { WorkspaceId = Ids.placeholderWorkspace
              ItemId = Ids.placeholderItem
              ConnectionId = FabricApp.connection app }
        let written = ResizeArray<string>()
        let write (itemFolder: string) (part: DefinitionPart) =
            let path = Path.Combine(folder, itemFolder, part.Path.Replace('/', Path.DirectorySeparatorChar))
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, part.Content)
            written.Add path
        let declared = declaredItems app
        for (kind, name) in declared do
            let itemFolder = $"{name}.{kind.FabricType}"
            write itemFolder { Path = ".platform"; Content = Definitions.platform kind.FabricType name }
            for part in definitionOf app ids true kind name do
                write itemFolder part
        let entry (find: string) (replace: string) =
            [ $"  - find_value: \"{find}\""
              "    replace_value:"
              $"      _ALL_: \"{replace}\"" ]
        let param =
            [ "find_replace:"
              yield! entry Ids.placeholderWorkspace "$workspace.id"
              for (kind, name) in declared do
                  yield! entry (Ids.placeholderItem kind.FabricType name) $"$items.{kind.FabricType}.{name}.id" ]
        let paramPath = Path.Combine(folder, "parameter.yml")
        File.WriteAllText(paramPath, String.concat "\n" param + "\n")
        written.Add paramPath
        List.ofSeq written
