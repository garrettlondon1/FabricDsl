module Program

open System
open System.Net.Http
open System.Threading
open SwaggerProvider

// Raw platform/swagger.json fails (NRE on external $refs). Use the bundled spec from specs/bundle.fsx.
[<Literal>]
let PlatformSpec = __SOURCE_DIRECTORY__ + "/../../specs/bundled/platform.json"

[<Literal>]
let SemanticModelSpec = __SOURCE_DIRECTORY__ + "/../../specs/bundled/semanticModel.json"

type Fabric = OpenApiClientProvider<PlatformSpec>
type FabricSemanticModel = OpenApiClientProvider<SemanticModelSpec>

let makeHttp () =
    new HttpClient(BaseAddress = Uri "https://api.fabric.microsoft.com/v1/")

// Typechecks only; never invoked against the live API.
let listWorkspaces (client: Fabric.Client) =
    client.WorkspacesListWorkspaces(None, None, None, CancellationToken.None)

let createItem (client: Fabric.Client) (workspaceId: Guid) =
    let part = Fabric.ItemDefinitionPart("model.bim", "e30=", Fabric.PayloadType.InlineBase64)
    let definition = Fabric.ItemDefinition([| part |], None)
    let req =
        Fabric.CreateItemRequest(
            "Sales", Fabric.ItemType.SemanticModel, Some "spike", None, definition, null, null, null)
    client.ItemsCreateItem(workspaceId, req, CancellationToken.None)

let getItemDefinition (client: Fabric.Client) (workspaceId: Guid) (itemId: Guid) =
    client.ItemsGetItemDefinition(workspaceId, itemId, None, CancellationToken.None)

let updateItemDefinition (client: Fabric.Client) (workspaceId: Guid) (itemId: Guid) (definition: Fabric.ItemDefinition) =
    client.ItemsUpdateItemDefinition(
        workspaceId, itemId, Fabric.UpdateItemDefinitionRequest(definition, null), Some true, CancellationToken.None)

[<EntryPoint>]
let main _ =
    use http = makeHttp ()
    let client = Fabric.Client(http)
    let smClient = FabricSemanticModel.Client(http)
    let ops (t: Type) =
        t.GetMethods()
        |> Array.filter (fun m -> m.DeclaringType = t && not m.IsSpecialName)
        |> Array.map (fun m -> m.Name)
    printfn "Platform client ops: %d" (ops (client.GetType())).Length
    printfn "SemanticModel client ops: %A" (ops (smClient.GetType()))
    ignore (listWorkspaces, createItem, getItemDefinition, updateItemDefinition)
    0
