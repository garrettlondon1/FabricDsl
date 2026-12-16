namespace FabricDsl

open System.Threading

/// One-call entry points over the whole stack.
[<RequireQualifiedAccess>]
module Fabric =

    /// Diff the app against a live tenant without changing anything.
    let planAsync (env: FabricEnvironment) (app: FabricApp) (ct: CancellationToken) =
        task {
            let app = FabricEnvironment.applyTo env app
            let client = FabricEnvironment.client env
            let! observed = Deploy.observe client app ct
            return Deploy.plan app observed
        }

    /// What would be created in an empty tenant. No network; the capacity is assumed to exist.
    let planOffline (app: FabricApp) =
        let capacities =
            app.Capacity
            |> Option.map (fun c -> { Id = "resolved at deploy"; DisplayName = c; Sku = ""; State = "" } : CapacityInfo)
            |> Option.toList
        Deploy.plan app { ObservedState.empty with Capacities = capacities }

    /// Create or update everything the app declares. Prints each step.
    let deployAsync (env: FabricEnvironment) (app: FabricApp) (ct: CancellationToken) =
        task {
            let app = FabricEnvironment.applyTo env app
            let client = FabricEnvironment.client env
            let! observed = Deploy.observe client app ct
            let p = Deploy.plan app observed
            return! Deploy.apply client app observed p (printfn "%s") ct
        }

    let plan env app = (planAsync env app CancellationToken.None).GetAwaiter().GetResult()
    let deploy env app = (deployAsync env app CancellationToken.None).GetAwaiter().GetResult()

    /// Write a Fabric Git / fabric-cicd folder. Returns the files written.
    let exportGit folder app = Deploy.exportGit folder app

    /// TMDL files for one model (for inspection or hand-off).
    let tmdl (model: SemanticModel) =
        Tmdl.render { WorkspaceId = Ids.placeholderWorkspace; LakehouseId = Ids.placeholderLakehouse (defaultArg model.Lakehouse "") } model

    let validate (app: FabricApp) = Validate.app app

    /// Promote everything in one deployment-pipeline stage to the next.
    let promoteAsync (env: FabricEnvironment) (pipelineName: string) (fromStage: string) (note: string option) (ct: CancellationToken) =
        Deploy.promote (FabricEnvironment.client env) pipelineName fromStage note ct

    let promote env pipelineName fromStage =
        (promoteAsync env pipelineName fromStage None CancellationToken.None).GetAwaiter().GetResult()
