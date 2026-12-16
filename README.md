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

## Pulling API data and files (scheduled jobs)

A notebook can pull external data and run on a schedule:

```fsharp
notebook "PullCrmOrders" {
    lakehouse "SalesLake"
    Api.get "https://api.contoso-crm.com/v2/orders" "crm"
    |> Api.bearer (Secret.keyVault "https://contoso-kv.vault.azure.net/" "crm-token")
    |> Api.records "data"          // dotted path to the record array
    |> Api.nextLink "paging.next"  // or pageNumber / offset / cursor
    |> Spark.restApi
    Spark.appendDelta "crm" "CrmOrders"
    Spark.download "https://partner.example.com/prices.csv" "Files/raw/prices.csv"
    Spark.readCsv "Files/raw/prices.csv" "prices"
    Spark.writeDelta "prices" "Prices"
    everyHours 6
}
```

- **Auth.** `Api.bearer`, `apiKeyHeader`, `apiKeyQuery`, `basic` and `oauth2` (client credentials) are supported.
- **Secrets.** `Secret.keyVault` compiles to `notebookutils.credentials.getSecret` at run time, using the identity that runs the notebook. Nothing secret is stored in the definition.
- **Retries.** Retries on 429 and 5xx honour `Retry-After`. Rows get an `_ingested_at` column; turn it off with `Api.noIngestStamp`.
- **Files.** Use `Spark.readCsv`, `readCsvWith`, `readJson`, `readParquet`, `readExcel` and `readExcelSheet` (the Excel readers need `openpyxl` in the Environment). `Spark.download` and `downloadWith` land HTTP files in `Files/`.
- **No-code alternative.** A pipeline Copy activity with the REST connector, using a Fabric Connection backed by a Key Vault reference.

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
