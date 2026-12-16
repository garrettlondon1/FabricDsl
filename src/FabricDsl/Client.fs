namespace FabricDsl

open System
open System.Net
open System.Net.Http
open System.Net.Http.Headers
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open System.Threading
open System.Threading.Tasks
open Azure.Core

exception FabricApiError of status: HttpStatusCode * code: string * message: string * body: string

type WorkspaceInfo =
    { Id: string
      DisplayName: string
      CapacityId: string option }

type CapacityInfo =
    { Id: string
      DisplayName: string
      Sku: string
      State: string }

type ItemInfo =
    { Id: string
      DisplayName: string
      Type: string }

type RoleAssignmentInfo =
    { PrincipalId: string
      PrincipalType: string
      Role: string }

type ClientOptions =
    { BaseUrl: Uri
      Scope: string
      MaxRetries: int
      /// Polling interval for long-running operations when the service does not send Retry-After.
      PollInterval: TimeSpan
      /// Overall timeout for one long-running operation.
      OperationTimeout: TimeSpan }

module ClientOptions =
    let defaults =
        { BaseUrl = Uri "https://api.fabric.microsoft.com/v1/"
          Scope = "https://api.fabric.microsoft.com/.default"
          MaxRetries = 5
          PollInterval = TimeSpan.FromSeconds 2.0
          OperationTimeout = TimeSpan.FromMinutes 10.0 }

/// Typed wrapper over the Fabric core REST API: auth, retries on 429/5xx, long-running
/// operations and continuation-token paging are handled here so callers never see them.
type FabricClient(http: HttpClient, getToken: CancellationToken -> Task<string>, options: ClientOptions) =

    let delay (ts: TimeSpan) (ct: CancellationToken) =
        if ts <= TimeSpan.Zero then Task.CompletedTask else Task.Delay(ts, ct)

    let retryAfter (resp: HttpResponseMessage) (fallback: TimeSpan) =
        match resp.Headers.RetryAfter with
        | null -> fallback
        | ra when ra.Delta.HasValue -> ra.Delta.Value
        | ra when ra.Date.HasValue -> max TimeSpan.Zero (ra.Date.Value - DateTimeOffset.UtcNow)
        | _ -> fallback

    let url (path: string) =
        if path.StartsWith "http" then Uri path else Uri(options.BaseUrl, path.TrimStart '/')

    let fail (resp: HttpResponseMessage) (body: string) =
        let code, msg =
            try
                let j = JsonNode.Parse body
                (string j["errorCode"], string j["message"])
            with _ ->
                ("", body)
        raise (FabricApiError(resp.StatusCode, code, msg, body))

    let rec send (meth: HttpMethod) (path: string) (body: JsonNode option) (attempt: int) (ct: CancellationToken) =
        task {
            let! token = getToken ct
            use req = new HttpRequestMessage(meth, url path)
            req.Headers.Authorization <- AuthenticationHeaderValue("Bearer", token)
            match body with
            | Some b -> req.Content <- new StringContent(b.ToJsonString(), Encoding.UTF8, "application/json")
            | None -> ()
            let! resp = http.SendAsync(req, ct)
            let transient =
                resp.StatusCode = HttpStatusCode.TooManyRequests
                || resp.StatusCode = HttpStatusCode.ServiceUnavailable
                || resp.StatusCode = HttpStatusCode.BadGateway
                || resp.StatusCode = HttpStatusCode.GatewayTimeout
            if transient && attempt < options.MaxRetries then
                let wait = retryAfter resp (TimeSpan.FromSeconds(Math.Pow(2.0, float attempt)))
                resp.Dispose()
                do! delay wait ct
                return! send meth path body (attempt + 1) ct
            else
                return resp
        }

    let readJson (resp: HttpResponseMessage) =
        task {
            let! text = resp.Content.ReadAsStringAsync()
            if not resp.IsSuccessStatusCode then fail resp text
            return if String.IsNullOrWhiteSpace text then null else JsonNode.Parse text
        }

    /// Poll a long-running operation until it finishes, then fetch its result (if any).
    let waitForOperation (resp: HttpResponseMessage) (ct: CancellationToken) =
        task {
            let opId =
                match resp.Headers.TryGetValues "x-ms-operation-id" with
                | true, v -> Seq.head v
                | _ -> null
            let location =
                if isNull resp.Headers.Location then $"operations/{opId}" else resp.Headers.Location.ToString()
            let mutable wait = retryAfter resp options.PollInterval
            let deadline = DateTimeOffset.UtcNow + options.OperationTimeout
            let mutable final: JsonNode = null
            while isNull final do
                if DateTimeOffset.UtcNow > deadline then
                    raise (TimeoutException $"Fabric operation {opId} did not finish in {options.OperationTimeout}.")
                do! delay wait ct
                use! r = send HttpMethod.Get location None 0 ct
                let! j = readJson r
                let status = if isNull j then "" else string j["status"]
                match status with
                | "Succeeded" -> final <- j
                | "Failed"
                | "Cancelled" ->
                    let err = if isNull j["error"] then "" else j["error"].ToJsonString()
                    raise (FabricApiError(HttpStatusCode.OK, status, $"Operation {opId} {status}: {err}", j.ToJsonString()))
                | _ -> wait <- retryAfter r options.PollInterval
            if isNull opId then
                return final
            else
                // Operations that produce nothing return 404/400 for /result; treat that as "no result".
                use! r = send HttpMethod.Get $"operations/{opId}/result" None 0 ct
                if r.IsSuccessStatusCode then
                    let! text = r.Content.ReadAsStringAsync()
                    return if String.IsNullOrWhiteSpace text then final else JsonNode.Parse text
                else
                    return final
        }

    let call (meth: HttpMethod) (path: string) (body: JsonNode option) (ct: CancellationToken) =
        task {
            use! resp = send meth path body 0 ct
            if resp.StatusCode = HttpStatusCode.Accepted then
                return! waitForOperation resp ct
            else
                return! readJson resp
        }

    let listAll (path: string) (ct: CancellationToken) =
        task {
            let results = ResizeArray<JsonNode>()
            let mutable next = path
            while not (isNull next) do
                let! page = call HttpMethod.Get next None ct
                for v in page["value"].AsArray() do
                    results.Add v
                let cont = page["continuationUri"]
                next <- if isNull cont then null else string cont
            return List.ofSeq results
        }

    let str (n: JsonNode) (key: string) =
        match n[key] with
        | null -> None
        | v -> Some(string v)

    let toItem (n: JsonNode) =
        { Id = string n["id"]
          DisplayName = string n["displayName"]
          Type = string n["type"] }

    static member Create(credential: TokenCredential, ?options: ClientOptions, ?http: HttpClient) =
        let options = defaultArg options ClientOptions.defaults
        let http = defaultArg http (new HttpClient())
        let getToken (ct: CancellationToken) =
            task {
                let! t = credential.GetTokenAsync(TokenRequestContext [| options.Scope |], ct)
                return t.Token
            }
        FabricClient(http, getToken, options)

    /// Raw access for APIs not wrapped below. Long-running operations are awaited.
    member _.Send(meth: HttpMethod, path: string, ?body: JsonNode, ?ct: CancellationToken) =
        call meth path body (defaultArg ct CancellationToken.None)

    member _.ListWorkspaces(?ct) =
        task {
            let! xs = listAll "workspaces" (defaultArg ct CancellationToken.None)
            return
                xs
                |> List.map (fun n ->
                    { Id = string n["id"]
                      DisplayName = string n["displayName"]
                      CapacityId = str n "capacityId" })
        }

    member _.ListCapacities(?ct) =
        task {
            let! xs = listAll "capacities" (defaultArg ct CancellationToken.None)
            return
                xs
                |> List.map (fun n ->
                    { Id = string n["id"]
                      DisplayName = string n["displayName"]
                      Sku = string n["sku"]
                      State = string n["state"] })
        }

    member _.CreateWorkspace(displayName: string, ?description: string, ?ct) =
        task {
            let body = JsonObject()
            body["displayName"] <- JsonValue.Create displayName
            description |> Option.iter (fun d -> body["description"] <- JsonValue.Create d)
            let! n = call HttpMethod.Post "workspaces" (Some body) (defaultArg ct CancellationToken.None)
            return
                { Id = string n["id"]
                  DisplayName = string n["displayName"]
                  CapacityId = str n "capacityId" }
        }

    member _.AssignToCapacity(workspaceId: string, capacityId: string, ?ct) =
        task {
            let body = JsonObject()
            body["capacityId"] <- JsonValue.Create capacityId
            let! _ = call HttpMethod.Post $"workspaces/{workspaceId}/assignToCapacity" (Some body) (defaultArg ct CancellationToken.None)
            return ()
        }

    member _.ListRoleAssignments(workspaceId: string, ?ct) =
        task {
            let! xs = listAll $"workspaces/{workspaceId}/roleAssignments" (defaultArg ct CancellationToken.None)
            return
                xs
                |> List.map (fun n ->
                    { PrincipalId = string (n["principal"]["id"])
                      PrincipalType = string (n["principal"]["type"])
                      Role = string n["role"] })
        }

    member _.AddRoleAssignment(workspaceId: string, principalId: string, principalType: string, role: string, ?ct) =
        task {
            let principal = JsonObject()
            principal["id"] <- JsonValue.Create principalId
            principal["type"] <- JsonValue.Create principalType
            let body = JsonObject()
            body["principal"] <- principal
            body["role"] <- JsonValue.Create role
            let! _ = call HttpMethod.Post $"workspaces/{workspaceId}/roleAssignments" (Some body) (defaultArg ct CancellationToken.None)
            return ()
        }

    member _.ListItems(workspaceId: string, ?ct) =
        task {
            let! xs = listAll $"workspaces/{workspaceId}/items" (defaultArg ct CancellationToken.None)
            return xs |> List.map toItem
        }

    static member internal DefinitionJson(parts: DefinitionPart list, ?format: string) =
        let arr = JsonArray()
        for p in parts do
            let o = JsonObject()
            o["path"] <- JsonValue.Create p.Path
            o["payload"] <- JsonValue.Create(Convert.ToBase64String(Encoding.UTF8.GetBytes p.Content))
            o["payloadType"] <- JsonValue.Create "InlineBase64"
            arr.Add o
        let d = JsonObject()
        format |> Option.iter (fun f -> d["format"] <- JsonValue.Create f)
        d["parts"] <- arr
        d

    /// Create an item. `itemType` is the Fabric item type (Lakehouse, SemanticModel, Notebook, ...).
    member _.CreateItem(workspaceId: string, itemType: string, displayName: string, ?definition: DefinitionPart list, ?format: string, ?creationPayload: JsonNode, ?ct) =
        task {
            let body = JsonObject()
            body["displayName"] <- JsonValue.Create displayName
            body["type"] <- JsonValue.Create itemType
            definition |> Option.iter (fun parts -> body["definition"] <- FabricClient.DefinitionJson(parts, ?format = format))
            creationPayload |> Option.iter (fun p -> body["creationPayload"] <- p.DeepClone())
            let! n = call HttpMethod.Post $"workspaces/{workspaceId}/items" (Some body) (defaultArg ct CancellationToken.None)
            // After an LRO the result may be the item or nothing; fall back to a lookup by name.
            if not (isNull n) && not (isNull n["id"]) then
                return toItem n
            else
                let! items = listAll $"workspaces/{workspaceId}/items?type={itemType}" (defaultArg ct CancellationToken.None)
                return
                    items
                    |> List.map toItem
                    |> List.find (fun i -> i.DisplayName = displayName)
        }

    member _.UpdateDefinition(workspaceId: string, itemId: string, definition: DefinitionPart list, ?format: string, ?ct) =
        task {
            let body = JsonObject()
            body["definition"] <- FabricClient.DefinitionJson(definition, ?format = format)
            let! _ =
                call HttpMethod.Post $"workspaces/{workspaceId}/items/{itemId}/updateDefinition" (Some body) (defaultArg ct CancellationToken.None)
            return ()
        }

    member _.GetDefinition(workspaceId: string, itemId: string, ?format: string, ?ct) =
        task {
            let q = format |> Option.map (fun f -> $"?format={f}") |> Option.defaultValue ""
            let! n = call HttpMethod.Post $"workspaces/{workspaceId}/items/{itemId}/getDefinition{q}" None (defaultArg ct CancellationToken.None)
            return
                [ for p in (n["definition"]["parts"]).AsArray() ->
                      { Path = string (p["path"])
                        Content = Encoding.UTF8.GetString(Convert.FromBase64String(string (p["payload"]))) } ]
        }

    member _.DeleteItem(workspaceId: string, itemId: string, ?ct) =
        task {
            let! _ = call HttpMethod.Delete $"workspaces/{workspaceId}/items/{itemId}" None (defaultArg ct CancellationToken.None)
            return ()
        }

    /// Trigger a semantic model refresh (Power BI API; needed for the calculated date table).
    member _.RefreshSemanticModel(workspaceId: string, semanticModelId: string, ?ct) =
        task {
            let! token = getToken (defaultArg ct CancellationToken.None)
            use req =
                new HttpRequestMessage(
                    HttpMethod.Post,
                    $"https://api.powerbi.com/v1.0/myorg/groups/{workspaceId}/datasets/{semanticModelId}/refreshes"
                )
            req.Headers.Authorization <- AuthenticationHeaderValue("Bearer", token)
            req.Content <- new StringContent("{\"type\":\"full\"}", Encoding.UTF8, "application/json")
            use! resp = http.SendAsync(req, defaultArg ct CancellationToken.None)
            let! text = resp.Content.ReadAsStringAsync()
            if not resp.IsSuccessStatusCode then fail resp text
        }
    /// Call a Power BI REST endpoint (myorg) with the same credential.
    member private _.PowerBi(meth: HttpMethod, path: string, body: string option, ct: CancellationToken) =
        task {
            let! token = getToken ct
            use req = new HttpRequestMessage(meth, $"https://api.powerbi.com/v1.0/myorg/{path}")
            req.Headers.Authorization <- AuthenticationHeaderValue("Bearer", token)
            body |> Option.iter (fun b -> req.Content <- new StringContent(b, Encoding.UTF8, "application/json"))
            use! resp = http.SendAsync(req, ct)
            let! text = resp.Content.ReadAsStringAsync()
            if not resp.IsSuccessStatusCode then fail resp text
        }

    /// Set a semantic model's scheduled refresh (Power BI API).
    member c.SetRefreshSchedule(workspaceId: string, semanticModelId: string, days: string list, times: string list, timeZone: string, ?ct) =
        let value = JsonObject()
        value["enabled"] <- JsonValue.Create true
        value["days"] <- JsonArray(days |> List.map (fun d -> JsonValue.Create d :> JsonNode) |> Array.ofList)
        value["times"] <- JsonArray(times |> List.map (fun t -> JsonValue.Create t :> JsonNode) |> Array.ofList)
        value["localTimeZoneId"] <- JsonValue.Create timeZone
        value["notifyOption"] <- JsonValue.Create "NoNotification"
        let body = JsonObject()
        body["value"] <- value
        c.PowerBi(HttpMethod.Patch, $"groups/{workspaceId}/datasets/{semanticModelId}/refreshSchedule", Some(body.ToJsonString()), defaultArg ct CancellationToken.None)

    // ---- Folders ------------------------------------------------------------------------

    /// Workspace folders as (id, displayName, parentFolderId).
    member _.ListFolders(workspaceId: string, ?ct) =
        task {
            let! xs = listAll $"workspaces/{workspaceId}/folders" (defaultArg ct CancellationToken.None)
            return xs |> List.map (fun n -> string n["id"], string n["displayName"], str n "parentFolderId")
        }

    member _.CreateFolder(workspaceId: string, displayName: string, ?parentFolderId: string, ?ct) =
        task {
            let body = JsonObject()
            body["displayName"] <- JsonValue.Create displayName
            parentFolderId |> Option.iter (fun p -> body["parentFolderId"] <- JsonValue.Create p)
            let! n = call HttpMethod.Post $"workspaces/{workspaceId}/folders" (Some body) (defaultArg ct CancellationToken.None)
            return string n["id"]
        }

    member _.MoveItem(workspaceId: string, itemId: string, folderId: string, ?ct) =
        task {
            let body = JsonObject()
            body["targetFolderId"] <- JsonValue.Create folderId
            let! _ = call HttpMethod.Post $"workspaces/{workspaceId}/items/{itemId}/move" (Some body) (defaultArg ct CancellationToken.None)
            return ()
        }

    // ---- OneLake shortcuts --------------------------------------------------------------

    /// Create (or overwrite) a shortcut. `shortcut` is {name, path, target}.
    member _.CreateShortcut(workspaceId: string, itemId: string, shortcut: JsonNode, ?ct) =
        task {
            let! _ =
                call HttpMethod.Post $"workspaces/{workspaceId}/items/{itemId}/shortcuts?shortcutConflictPolicy=CreateOrOverwrite" (Some shortcut) (defaultArg ct CancellationToken.None)
            return ()
        }

    /// Existing shortcuts as (path, name).
    member _.ListShortcuts(workspaceId: string, itemId: string, ?ct) =
        task {
            let! xs = listAll $"workspaces/{workspaceId}/items/{itemId}/shortcuts" (defaultArg ct CancellationToken.None)
            return xs |> List.map (fun n -> string n["path"], string n["name"])
        }

    // ---- Job scheduler ------------------------------------------------------------------

    /// Create a job schedule. `jobType` is e.g. RunNotebook or Pipeline. `configuration` is the schedule body.
    member _.CreateSchedule(workspaceId: string, itemId: string, jobType: string, configuration: JsonNode, ?ct) =
        task {
            let! _ =
                call HttpMethod.Post $"workspaces/{workspaceId}/items/{itemId}/jobs/{jobType}/schedules" (Some configuration) (defaultArg ct CancellationToken.None)
            return ()
        }

    member _.ListSchedules(workspaceId: string, itemId: string, jobType: string, ?ct) =
        listAll $"workspaces/{workspaceId}/items/{itemId}/jobs/{jobType}/schedules" (defaultArg ct CancellationToken.None)

    /// Run an item job on demand (e.g. RunNotebook, Pipeline).
    member _.RunJob(workspaceId: string, itemId: string, jobType: string, ?ct) =
        task {
            let! _ = call HttpMethod.Post $"workspaces/{workspaceId}/items/{itemId}/jobs/instances?jobType={jobType}" None (defaultArg ct CancellationToken.None)
            return ()
        }

    // ---- Tags and domains ---------------------------------------------------------------

    /// Tenant tags as (id, displayName).
    member _.ListTags(?ct) =
        task {
            let! xs = listAll "tags" (defaultArg ct CancellationToken.None)
            return xs |> List.map (fun n -> string n["id"], string n["displayName"])
        }

    /// Create tenant tags (requires Fabric admin).
    member _.CreateTags(names: string list, ?ct) =
        task {
            let tags = JsonArray()
            for n in names do
                let o = JsonObject()
                o["displayName"] <- JsonValue.Create n
                tags.Add o
            let body = JsonObject()
            body["createTagsRequest"] <- tags
            let! _ = call HttpMethod.Post "admin/tags/bulkCreateTags" (Some body) (defaultArg ct CancellationToken.None)
            return ()
        }

    member _.ApplyTags(workspaceId: string, itemId: string, tagIds: string list, ?ct) =
        task {
            let body = JsonObject()
            body["tags"] <- JsonArray(tagIds |> List.map (fun t -> JsonValue.Create t :> JsonNode) |> Array.ofList)
            let! _ = call HttpMethod.Post $"workspaces/{workspaceId}/items/{itemId}/applyTags" (Some body) (defaultArg ct CancellationToken.None)
            return ()
        }

    /// Domains as (id, displayName). Requires Fabric admin.
    member _.ListDomains(?ct) =
        task {
            let! n = call HttpMethod.Get "admin/domains" None (defaultArg ct CancellationToken.None)
            return [ for d in n["domains"].AsArray() -> string d["id"], string d["displayName"] ]
        }

    member _.AssignDomain(domainId: string, workspaceIds: string list, ?ct) =
        task {
            let body = JsonObject()
            body["workspacesIds"] <- JsonArray(workspaceIds |> List.map (fun w -> JsonValue.Create w :> JsonNode) |> Array.ofList)
            let! _ = call HttpMethod.Post $"admin/domains/{domainId}/assignWorkspaces" (Some body) (defaultArg ct CancellationToken.None)
            return ()
        }

    // ---- Git integration ----------------------------------------------------------------

    /// Connect the workspace to Git. `details` is gitProviderDetails; `credentials` is optional myGitCredentials.
    member _.GitConnect(workspaceId: string, details: JsonNode, ?credentials: JsonNode, ?ct) =
        task {
            let body = JsonObject()
            body["gitProviderDetails"] <- details.DeepClone()
            credentials |> Option.iter (fun c -> body["myGitCredentials"] <- c.DeepClone())
            let! _ = call HttpMethod.Post $"workspaces/{workspaceId}/git/connect" (Some body) (defaultArg ct CancellationToken.None)
            return ()
        }

    /// Initialize the connection. Returns (requiredAction, workspaceHead, remoteCommitHash).
    member _.GitInitialize(workspaceId: string, ?preferWorkspace: bool, ?ct) =
        task {
            let body = JsonObject()
            body["initializationStrategy"] <-
                JsonValue.Create(if defaultArg preferWorkspace true then "PreferWorkspace" else "PreferRemote")
            let! n = call HttpMethod.Post $"workspaces/{workspaceId}/git/initializeConnection" (Some body) (defaultArg ct CancellationToken.None)
            return
                if isNull n then ("None", None, None)
                else (defaultArg (str n "requiredAction") "None", str n "workspaceHead", str n "remoteCommitHash")
        }

    member _.GitCommitAll(workspaceId: string, comment: string, ?workspaceHead: string, ?ct) =
        task {
            let body = JsonObject()
            body["mode"] <- JsonValue.Create "All"
            body["comment"] <- JsonValue.Create comment
            workspaceHead |> Option.iter (fun h -> body["workspaceHead"] <- JsonValue.Create h)
            let! _ = call HttpMethod.Post $"workspaces/{workspaceId}/git/commitToGit" (Some body) (defaultArg ct CancellationToken.None)
            return ()
        }

    member _.GitUpdateFromRemote(workspaceId: string, workspaceHead: string option, remoteCommitHash: string, ?ct) =
        task {
            let body = JsonObject()
            workspaceHead |> Option.iter (fun h -> body["workspaceHead"] <- JsonValue.Create h)
            body["remoteCommitHash"] <- JsonValue.Create remoteCommitHash
            let policy = JsonObject()
            policy["conflictResolutionType"] <- JsonValue.Create "Workspace"
            policy["conflictResolutionPolicy"] <- JsonValue.Create "PreferRemote"
            body["conflictResolution"] <- policy
            let! _ = call HttpMethod.Post $"workspaces/{workspaceId}/git/updateFromGit" (Some body) (defaultArg ct CancellationToken.None)
            return ()
        }

    /// Current Git connection state: NotConnected, Connected or ConnectedAndInitialized.
    member _.GitConnectionState(workspaceId: string, ?ct) =
        task {
            let! n = call HttpMethod.Get $"workspaces/{workspaceId}/git/connection" None (defaultArg ct CancellationToken.None)
            return if isNull n then "NotConnected" else defaultArg (str n "gitConnectionState") "NotConnected"
        }

    // ---- Deployment pipelines -----------------------------------------------------------

    /// Deployment pipelines as (id, displayName).
    member _.ListDeploymentPipelines(?ct) =
        task {
            let! xs = listAll "deploymentPipelines" (defaultArg ct CancellationToken.None)
            return xs |> List.map (fun n -> string n["id"], string n["displayName"])
        }

    member _.CreateDeploymentPipeline(displayName: string, stages: string list, ?ct) =
        task {
            let arr = JsonArray()
            for s in stages do
                let o = JsonObject()
                o["displayName"] <- JsonValue.Create s
                o["isPublic"] <- JsonValue.Create false
                arr.Add o
            let body = JsonObject()
            body["displayName"] <- JsonValue.Create displayName
            body["stages"] <- arr
            let! n = call HttpMethod.Post "deploymentPipelines" (Some body) (defaultArg ct CancellationToken.None)
            return string n["id"]
        }

    /// Stages as (id, displayName, order, workspaceId).
    member _.ListStages(pipelineId: string, ?ct) =
        task {
            let! xs = listAll $"deploymentPipelines/{pipelineId}/stages" (defaultArg ct CancellationToken.None)
            return
                xs
                |> List.map (fun n -> string n["id"], string n["displayName"], int (n["order"].GetValue<int>()), str n "workspaceId")
                |> List.sortBy (fun (_, _, o, _) -> o)
        }

    member _.AssignStageWorkspace(pipelineId: string, stageId: string, workspaceId: string, ?ct) =
        task {
            let body = JsonObject()
            body["workspaceId"] <- JsonValue.Create workspaceId
            let! _ = call HttpMethod.Post $"deploymentPipelines/{pipelineId}/stages/{stageId}/assignWorkspace" (Some body) (defaultArg ct CancellationToken.None)
            return ()
        }

    /// Deploy every item from one stage to the next.
    member _.DeployStage(pipelineId: string, sourceStageId: string, targetStageId: string, ?note: string, ?ct) =
        task {
            let body = JsonObject()
            body["sourceStageId"] <- JsonValue.Create sourceStageId
            body["targetStageId"] <- JsonValue.Create targetStageId
            note |> Option.iter (fun n -> body["note"] <- JsonValue.Create n)
            let! _ = call HttpMethod.Post $"deploymentPipelines/{pipelineId}/deploy" (Some body) (defaultArg ct CancellationToken.None)
            return ()
        }

    // ---- Misc item operations -----------------------------------------------------------

    member _.ProvisionIdentity(workspaceId: string, ?ct) =
        task {
            let! _ = call HttpMethod.Post $"workspaces/{workspaceId}/provisionIdentity" None (defaultArg ct CancellationToken.None)
            return ()
        }

    member _.PublishEnvironment(workspaceId: string, environmentId: string, ?ct) =
        task {
            let! _ = call HttpMethod.Post $"workspaces/{workspaceId}/environments/{environmentId}/staging/publish" None (defaultArg ct CancellationToken.None)
            return ()
        }

    member _.StartMirroring(workspaceId: string, mirroredDatabaseId: string, ?ct) =
        task {
            let! _ = call HttpMethod.Post $"workspaces/{workspaceId}/mirroredDatabases/{mirroredDatabaseId}/startMirroring" None (defaultArg ct CancellationToken.None)
            return ()
        }
