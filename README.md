# FabricDsl

Declare a Microsoft Fabric workspace, lakehouse, notebooks and Direct Lake semantic model in a few lines of F#, then plan, export or deploy it.

```fsharp
open FabricDsl

let sales =
    fabric {
        workspace "Contoso Sales"
        capacity "contosof64"
        adminGroup "<entra-group-object-id>"
        lakehouse "SalesLake"

        notebook "LoadSales" {
            lakehouse "SalesLake"
            Spark.readCsv "Files/raw/orders.csv" "orders"
            Spark.writeDelta "orders" "Orders"
        }

        semanticModel "Sales" {
            directLake "SalesLake"
            dateTable "Calendar" "Orders.OrderDate"   // adds Calendar + relationship
            table "Orders" {
                column "CustomerId" Int64
                column "OrderDate" DateTime
                column "Amount" Decimal
                measureFormatted "Revenue" "$#,0.00" (Sum "Amount")
            }
            table "Customers" { column "CustomerId" Int64; column "Region" String }
            relate "Orders.CustomerId" "Customers.CustomerId"
        }
    }

Fabric.validate sales            // string list of problems
Fabric.planOffline sales         // what a deploy would do, no network
Fabric.exportGit "./out" sales   // Fabric Git / fabric-cicd folder layout
// Fabric.deploy (FabricEnvironment.create "dev") sales   // live, via Azure.Identity
```

See `samples/Contoso.fsx` for a runnable version that uses most features.

## What you can declare

| Area | DSL |
|---|---|
| Workspace | `description`, `capacity`, role helpers (`adminGroup`, `viewerServicePrincipal`, …), `workspaceIdentity`, `tags`, `domain`, `folder "Bronze/Raw" [items]`, `connection`, `prune` |
| CI/CD | `gitHub` / `azureDevOps`, `deploymentPipeline`, `variables { stringVar …; valueSet … }`, `Fabric.promote` |
| Lakehouse | `lakehouse` / `lakehouseWithSchemas { shortcut …; adlsShortcut …; s3Shortcut …; gcsShortcut … }` |
| Compute | `notebook { useEnvironment; daily [..] }`, `environment { runtime; pip; executors; sparkProperty }` |
| Orchestration | `pipeline { runNotebook; refreshModel; invokePipeline; waitSeconds }`, schedules (`everyMinutes`, `everyHours`, `daily`, `weekly`, `inTimeZone`) |
| Semantic model | Direct Lake or `importFrom`, `dateTable`, `relate`, `role { filter; hideColumn; members }`, `hierarchy`, `calculatedColumn`, `Ytd` / `PriorYear` / `Divide`, `displayFolder`, `formatted`, `sortBy`, `incrementalRefresh`, `calculationGroup`, `perspective`, `translation`, `refreshSchedule` |
| Reports | `report "R" "Model" { page "P" [ card …; barChart …; slicer … ] }` (thin PBIR) |
| Other items | `warehouse`, `eventhouse`, `kqlDatabase`, `eventstream`, `dataflow { query … }`, `mirroredDatabase { mirrorTable … }` |

`Fabric.exportGit` also writes a fabric-cicd `parameter.yml` from variable value sets.

## Layers

| Layer | File | What it does |
|---|---|---|
| DSL | `Dsl.fs` | Computation expressions `fabric`, `notebook`, `semanticModel`, `table` |
| Model | `Model.fs` | Plain records plus `Validate` |
| TMDL | `Tmdl.fs` | Emits the semantic model definition (`definition.pbism`, `*.tmdl`) with deterministic ids |
| Spark | `Spark.fs` | Typed Spark steps compiled to PySpark notebook cells |
| Client | `Client.fs` | Fabric REST client: auth, 429 retry with Retry-After, long-running operations, continuation paging |
| Deploy | `Deploy.fs` | Observe, plan (pure diff), apply, and Git export |
| Facade | `Fabric.fs` | `validate`, `tmdl`, `planOffline`, `plan`, `deploy`, `exportGit` |

The library ships as a single project. The plan proposed several; one package is simpler to consume.

## Design notes

- **OpenAPI type provider.** SwaggerProvider 4.3.1 can load the bundled spec from `microsoft/fabric-rest-api-specs` (see `specs/bundle.fsx`). It does not handle long-running operations or paging. It types `ItemType` as a closed enum and definition payloads as `obj`. Use it as an escape hatch for endpoints the hand-written client does not cover.
- **F# on Spark.** .NET for Apache Spark is deprecated. Fable.Python targets Python 3.12, while the Fabric runtime currently runs 3.11. FabricDsl therefore models Spark steps in F# and emits PySpark text.
- **Caveats.**
  - Roles need Entra object ids.
  - Model refresh may need a Power BI scope token.
  - Direct Lake models with a calculated date table need a refresh after deployment, and the plan adds it.

## Build and test

```
dotnet build
dotnet test
dotnet fsi samples/Contoso.fsx
```
