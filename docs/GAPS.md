# DSL gap analysis (from Microsoft Learn, 2026-12)

> **Status:** every P1, P2 and P3 item below is now implemented. See the README's *What you can declare* section. Formats that can't be checked offline (PBIR report, Environment publish, mirroring.json, schedule payloads, tags and domains endpoints) still need a live-tenant smoke test.

**Current scope:** workspace, description, capacity and roles; lakehouse (with schemas); notebook made of Spark steps or raw cells; Direct Lake semantic model with tables, columns, simple measures, a date table, relationships and culture.

## P1 — what most firms need first

| Feature | Fabric source | Proposed DSL |
|---|---|---|
| Row-level security roles | TMDL `role` + `tablePermission` | `role "EastSales" { filter "Customers" "[Region] = \"East\""; members [...] }` |
| Object-level security | TMDL `columnPermission` / `metadataPermission: none` | `hideFrom "Role" "Customers.Email"` |
| Hierarchies | TMDL `hierarchy` / `level` | `hierarchy "Geo" [ "Region"; "City" ]` |
| Display folders, descriptions, sort-by column, summarizeBy | TMDL column/measure properties | `column "Month" String |> sortBy "MonthNo" |> folder "Dates"` |
| Calculated columns | TMDL `column X = <DAX>` | `calcColumn "Margin" "[Amount]-[Cost]"` |
| Richer measures (time intelligence, ratios) | DAX | `Ytd "Revenue"`, `Divide(a, b)`, `PriorYear "Revenue"` helpers |
| OneLake shortcuts | `POST /workspaces/{id}/items/{id}/shortcuts` (ADLS Gen2, S3, GCS, OneLake, Dataverse, SharePoint) | `lakehouse "L" { shortcut "Raw" (adls "https://…" "container/path" connId) }` |
| Data pipelines + schedules | DataPipeline item definition (`pipeline-content.json`); Job Scheduler API | `pipeline "Nightly" { runNotebook "LoadSales"; refreshModel "Sales" }` + `schedule (daily "02:00")` |
| Notebook / model schedules | `items/{id}/jobs/{type}/schedules` | `notebook "N" { schedule (hourly 4) }` |
| Model refresh schedule | Power BI `refreshSchedule` API | `refreshSchedule [ "06:00"; "18:00" ]` |
| Report (thin PBIR) on the model | Report definition (`definition.pbir`, `report.json`, pages) | `report "Sales Overview" { page "Summary" { card "Revenue"; bar "Revenue" by "Region" } }` |

## P2 — CI/CD and multi-environment

| Feature | Fabric source | Proposed DSL |
|---|---|---|
| Variable libraries | VariableLibrary item (`variables.json`, `valueSets/*.json`) | `variables { var "LakePath" "dev-path"; valueSet "prod" [...] }` |
| Deployment pipelines (dev/test/prod) | `/deploymentPipelines` stages, assign workspace, deploy | `environments [ dev; test; prod ]` mapping onto stages |
| Git integration | `/git/connect`, `initializeConnection`, `commitToGit`, `updateFromGit` | `gitRepo (github "org/repo" "main" "fabric/")` |
| Workspace folders | Folders API | `folder "Bronze" { lakehouse ... }` |
| Tags / domains | Tags API, Admin domains | `tags [ "finance" ]`, `domain "Sales"` |
| Workspace identity / connections | Workspace identity, Connections API | `workspaceIdentity`; `connection "AdlsProd" (adls ...)` |
| Deletion / prune mode | Delete Item (soft delete + retention) | `Fabric.deploy { prune = true }` |

## P3 — more item types

| Item | Notes |
|---|---|
| Warehouse (+ SQL views via definition) | Common for SQL-first firms |
| Spark Environment | Libraries, Spark pool and runtime version, attached to notebooks |
| Dataflow Gen2 | Power Query ingestion for low-code teams |
| Eventhouse / KQL database, Eventstream | Real-time scenarios |
| Mirrored database | Mirroring from Azure SQL, Snowflake or Cosmos DB |
| Import / DirectQuery partitions, incremental refresh | Non–Direct Lake models (M expressions, `refreshPolicy`) |
| Calculation groups, translations, perspectives, field parameters | Advanced TMDL |

## Suggested order
1. RLS/OLS roles, hierarchies, column properties, calculated columns, DAX helpers — TMDL only, no new REST.
2. Shortcuts, then pipeline + schedules — turns the DSL into a full ingest → model loop.
3. Thin report generation from the model.
4. Variable library + deployment pipelines for dev/test/prod.
