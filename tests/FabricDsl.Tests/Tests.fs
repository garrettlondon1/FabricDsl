module FabricDsl.Tests

open System
open System.IO
open System.Net
open System.Net.Http
open System.Threading
open System.Threading.Tasks
open Xunit
open FabricDsl

let app =
    fabric {
        workspace "Contoso Sales"
        capacity "contosof64"
        adminGroup "g1"
        lakehouse "SalesLake"

        notebook "LoadSales" {
            lakehouse "SalesLake"
            Spark.readCsv "Files/orders.csv" "orders"
            Spark.writeDelta "orders" "Orders"
            cell "print('custom')"
            Spark.readTable "Orders" "o"
        }

        semanticModel "Sales" {
            directLake "SalesLake"
            dateTable "Calendar" "Orders.OrderDate"

            table "Orders" {
                column "CustomerId" Int64
                column "OrderDate" DateTime
                column "Amount" Decimal
                measure "Revenue" (Sum "Amount")
            }

            table "Customers" {
                column "CustomerId" Int64
                column "Region" String
            }

            relate "Orders.CustomerId" "Customers.CustomerId"
        }
    }

let model = app.Models.Head

// ---------- DSL ----------

[<Fact>]
let ``DSL builds the expected app`` () =
    Assert.Equal("Contoso Sales", app.Workspace)
    Assert.Equal(Some "contosof64", app.Capacity)
    Assert.Equal<RoleAssignment list>([ { PrincipalId = "g1"; Kind = Group; Role = Admin } ], app.Roles)
    Assert.Equal<string list>([ "SalesLake" ], app.Lakehouses |> List.map (fun l -> l.Name))
    Assert.Equal(Some "SalesLake", model.Lakehouse)
    Assert.Equal<string list>([ "Orders"; "Customers" ], model.Tables |> List.map (fun t -> t.Name))
    Assert.Empty(Fabric.validate app)

[<Fact>]
let ``dateTable adds the date relationship`` () =
    Assert.True(model.DateTable.IsSome)
    Assert.Contains(
        { FromTable = "Orders"; FromColumn = "OrderDate"; ToTable = "Calendar"; ToColumn = "Date"; Cardinality = ManyToOne },
        model.Relationships
    )

[<Fact>]
let ``notebook groups consecutive spark steps into cells`` () =
    let nb = app.Notebooks.Head
    Assert.Equal(Some "SalesLake", nb.DefaultLakehouse)
    Assert.Equal(3, nb.Cells.Length)
    Assert.Contains("Files/orders.csv", nb.Cells[0])
    Assert.Contains("saveAsTable", nb.Cells[0])
    Assert.Equal("print('custom')", nb.Cells[1])

// ---------- TMDL ----------

[<Fact>]
let ``TMDL renders tables, measures, Direct Lake partition and relationships`` () =
    let parts = Fabric.tmdl model |> List.map (fun p -> p.Path, p.Content) |> Map.ofList
    let orders = parts["definition/tables/Orders.tmdl"]
    Assert.Contains("table Orders", orders)
    Assert.Contains("measure Revenue = SUM('Orders'[Amount])", orders)
    Assert.Contains("dataType: int64", orders)
    Assert.Contains("mode: directLake", orders)
    Assert.Contains("expressionSource: 'DirectLake - SalesLake'", orders)
    Assert.True(parts.ContainsKey "definition/tables/Calendar.tmdl")
    Assert.Contains("toColumn: Customers.CustomerId", parts["definition/relationships.tmdl"])
    Assert.True(parts.ContainsKey "definition.pbism")

[<Fact>]
let ``TMDL is deterministic`` () =
    Assert.Equal<DefinitionPart list>(Fabric.tmdl model, Fabric.tmdl model)

// ---------- Validation ----------

[<Fact>]
let ``validation catches bad references`` () =
    let bad =
        fabric {
            workspace "W"
            semanticModel "M" {
                directLake "Missing"
                table "T" { column "A" Int64 }
                relate "T.A" "Nope.B"
            }
        }
    let errors = Fabric.validate bad
    Assert.NotEmpty errors
    Assert.Contains(errors, fun e -> e.Contains "Missing")
    Assert.Contains(errors, fun e -> e.Contains "Nope")

[<Fact>]
let ``validation requires a workspace name`` () =
    Assert.NotEmpty(Fabric.validate FabricApp.empty)

// ---------- Plan ----------

[<Fact>]
let ``plan against empty tenant creates everything`` () =
    let p = Deploy.plan app { ObservedState.empty with Capacities = [ { Id = "cap1"; DisplayName = "contosof64"; Sku = "F64"; State = "Active" } ] }
    Assert.Empty p.Errors
    Assert.Equal<DeployStep list>(
        [ CreateWorkspace "Contoso Sales"
          AssignCapacity("contosof64", "cap1")
          AddRole { PrincipalId = "g1"; Kind = Group; Role = Admin }
          CreateItem(LakehouseItem, "SalesLake")
          CreateItem(NotebookItem, "LoadSales")
          CreateItem(SemanticModelItem, "Sales")
          RefreshModel "Sales" ],
        p.Steps
    )
    Assert.StartsWith("Plan for workspace 'Contoso Sales'", string p)

[<Fact>]
let ``plan against existing workspace only updates definitions`` () =
    let observed =
        { Workspace = Some { Id = "ws"; DisplayName = "Contoso Sales"; CapacityId = Some "cap1" }
          Capacities = [ { Id = "cap1"; DisplayName = "contosof64"; Sku = "F64"; State = "Active" } ]
          Items =
            [ { Id = "1"; DisplayName = "SalesLake"; Type = "Lakehouse" }
              { Id = "2"; DisplayName = "LoadSales"; Type = "Notebook" }
              { Id = "3"; DisplayName = "Sales"; Type = "SemanticModel" } ]
          Roles = [ { PrincipalId = "g1"; PrincipalType = "Group"; Role = "Admin" } ] }
    let p = Deploy.plan app observed
    Assert.Equal<DeployStep list>(
        [ UpdateItem(NotebookItem, "LoadSales"); UpdateItem(SemanticModelItem, "Sales"); RefreshModel "Sales" ],
        p.Steps
    )

[<Fact>]
let ``plan errors on unknown capacity but offline plan does not`` () =
    Assert.NotEmpty((Deploy.plan app ObservedState.empty).Errors)
    Assert.Empty((Fabric.planOffline app).Errors)

// ---------- Export ----------

[<Fact>]
let ``exportGit writes a Fabric Git folder`` () =
    let dir = Path.Combine(Path.GetTempPath(), "fabricdsl-test-" + Guid.NewGuid().ToString "N")
    try
        Fabric.exportGit dir app |> ignore
        Assert.True(File.Exists(Path.Combine(dir, "Sales.SemanticModel", "definition", "tables", "Orders.tmdl")))
        Assert.True(File.Exists(Path.Combine(dir, "LoadSales.Notebook", "notebook-content.py")))
        Assert.True(File.Exists(Path.Combine(dir, "SalesLake.Lakehouse", ".platform")))
        Assert.True(File.Exists(Path.Combine(dir, "parameter.yml")))
    finally
        if Directory.Exists dir then Directory.Delete(dir, true)

// ---------- Spark ----------

[<Fact>]
let ``spark steps compile to PySpark`` () =
    let py = Spark.compile [ Spark.readTable "Orders" "o"; Spark.filter "o" "Amount > 0"; Spark.writeDelta "o" "Big" ]
    Assert.Contains("spark.read.table(\"Orders\")", py)
    Assert.Contains("o.filter(\"Amount > 0\")", py)
    Assert.Contains("mode(\"overwrite\")", py)

// ---------- Client ----------

type FakeHandler(respond: HttpRequestMessage -> HttpResponseMessage) =
    inherit HttpMessageHandler()
    member val Requests = ResizeArray<string>()
    override this.SendAsync(req, _) =
        this.Requests.Add($"{req.Method} {req.RequestUri.PathAndQuery}")
        Task.FromResult(respond req)

let json (status: HttpStatusCode) (body: string) =
    new HttpResponseMessage(status, Content = new StringContent(body))

let clientWith (handler: FakeHandler) =
    let opts = { ClientOptions.defaults with PollInterval = TimeSpan.Zero }
    FabricClient(new HttpClient(handler), (fun _ -> Task.FromResult "token"), opts)

let noRetryAfter (r: HttpResponseMessage) =
    r.Headers.RetryAfter <- Headers.RetryConditionHeaderValue(TimeSpan.Zero)
    r

[<Fact>]
let ``client retries 429 then succeeds`` () =
    let mutable n = 0
    let h =
        FakeHandler(fun _ ->
            n <- n + 1
            if n = 1 then json HttpStatusCode.TooManyRequests "" |> noRetryAfter
            else json HttpStatusCode.OK """{"value":[{"id":"w1","displayName":"A"}]}""")
    let ws = (clientWith h).ListWorkspaces().Result
    Assert.Equal(2, n)
    Assert.Equal("w1", ws.Head.Id)

[<Fact>]
let ``client follows continuationUri`` () =
    let h =
        FakeHandler(fun req ->
            if req.RequestUri.Query.Contains "token=2" then
                json HttpStatusCode.OK """{"value":[{"id":"b","displayName":"B","type":"Notebook"}]}"""
            else
                json HttpStatusCode.OK """{"value":[{"id":"a","displayName":"A","type":"Lakehouse"}],"continuationUri":"https://api.fabric.microsoft.com/v1/workspaces/w/items?token=2"}""")
    let items = (clientWith h).ListItems("w").Result
    Assert.Equal<string list>([ "a"; "b" ], items |> List.map (fun i -> i.Id))

[<Fact>]
let ``client waits for long-running operations`` () =
    let mutable polls = 0
    let h =
        FakeHandler(fun req ->
            let path = req.RequestUri.AbsolutePath
            if req.Method = HttpMethod.Post then
                let r = new HttpResponseMessage(HttpStatusCode.Accepted)
                r.Headers.Add("x-ms-operation-id", "op1")
                r.Headers.Location <- Uri "https://api.fabric.microsoft.com/v1/operations/op1"
                noRetryAfter r
            elif path.EndsWith "/result" then
                json HttpStatusCode.OK """{"id":"item1","displayName":"Sales","type":"SemanticModel"}"""
            else
                polls <- polls + 1
                if polls < 2 then json HttpStatusCode.OK """{"status":"Running"}""" |> noRetryAfter
                else json HttpStatusCode.OK """{"status":"Succeeded"}""")
    let item = (clientWith h).CreateItem("w", "SemanticModel", "Sales").Result
    Assert.Equal("item1", item.Id)
    Assert.Equal(2, polls)

[<Fact>]
let ``client raises FabricApiError with error code`` () =
    let h = FakeHandler(fun _ -> json HttpStatusCode.BadRequest """{"errorCode":"InvalidInput","message":"bad"}""")
    let ex = Assert.ThrowsAny<exn>(fun () -> (clientWith h).ListWorkspaces().Result |> ignore)
    match ex.GetBaseException() with
    | FabricApiError(status, code, _, _) ->
        Assert.Equal(HttpStatusCode.BadRequest, status)
        Assert.Equal("InvalidInput", code)
    | other -> failwithf "unexpected %O" other

// ---------- Full feature surface ----------

let full =
    fabric {
        workspace "Contoso Full"
        description "Everything"
        capacity "contosof64"
        adminGroup "g1"
        viewerGroup "g2"
        workspaceIdentity
        tags [ "finance"; "gold" ]
        domain "Sales"
        folder "Bronze/Raw" [ "RawLake" ]
        prune

        lakehouse "RawLake" {
            shortcut "Ext" "Tables" "SalesLake" "Tables/Orders"
        }
        lakehouse "SalesLake"
        warehouse "SalesWh"

        environment "SparkEnv" {
            runtime "1.3"
            pip "pandas" "2.2.0"
        }

        notebook "LoadSales" {
            lakehouse "SalesLake"
            useEnvironment "SparkEnv"
            daily [ "06:00" ]
            cell "print(1)"
        }

        pipeline "Nightly" {
            runNotebook "LoadSales"
            refreshModel "Sales"
            daily [ "02:00" ]
        }

        semanticModel "Sales" {
            directLake "SalesLake"
            dateTable "Calendar" "Orders.OrderDate"
            dailyRefresh [ "07:00" ]

            table "Orders" {
                column "CustomerId" Int64 |> hidden
                column "OrderDate" DateTime
                column "Amount" Decimal |> formatted "#,0.00"
                measure "Revenue" (Sum "Amount") |> displayFolder "KPIs"
            }

            table "Customers" {
                column "CustomerId" Int64
                column "Country" String
                column "City" String
                hierarchy "Geo" [ "Country"; "City" ]
            }

            relate "Orders.CustomerId" "Customers.CustomerId"

            role "EU" {
                filter "Customers" "[Country] = \"DE\""
            }

            calculationGroup "Time" [ "Current", "SELECTEDMEASURE()" ]
        }

        report "SalesReport" "Sales" {
            page "Overview" [ card "Orders.Revenue"; barChart "Orders.Revenue" "Customers.Country" ]
        }

        variables "Config" {
            stringVar "Env" "dev"
        }
    }

[<Fact>]
let ``full DSL validates and populates every item`` () =
    Assert.True(List.isEmpty (Fabric.validate full), String.concat " | " (Fabric.validate full))
    Assert.Equal(Some "Everything", full.Description)
    Assert.True full.WorkspaceIdentity
    Assert.True full.Prune
    Assert.Equal<string list>([ "finance"; "gold" ], full.Tags)
    Assert.Single full.Environments |> ignore
    Assert.Single full.Pipelines |> ignore
    Assert.Single full.Reports |> ignore
    Assert.Single full.VariableLibraries |> ignore
    Assert.Equal<string list>([ "SalesWh" ], full.Warehouses)

[<Fact>]
let ``full TMDL renders roles, hierarchies, formats and calc groups`` () =
    let m = full.Models.Head
    let all = Fabric.tmdl m |> List.map (fun p -> p.Content) |> String.concat "\n"
    Assert.Contains("hierarchy Geo", all)
    Assert.Contains("role EU", all)
    Assert.Contains("formatString: #,0.00", all)
    Assert.Contains("displayFolder: KPIs", all)
    Assert.Contains("isHidden", all)
    Assert.Contains("calculationGroup", all)

[<Fact>]
let ``import mode emits import partitions`` () =
    let m =
        semanticModel "M" {
            importFrom "L"
            table "T" { column "A" Int64 }
        }
    let all = Fabric.tmdl m |> List.map (fun p -> p.Content) |> String.concat "\n"
    Assert.Contains("mode: import", all)

[<Fact>]
let ``full offline plan includes the new steps`` () =
    let p = Fabric.planOffline full
    Assert.True(List.isEmpty p.Errors, String.concat " | " p.Errors)
    let has f = p.Steps |> List.exists f
    Assert.True(has (function ProvisionIdentity -> true | _ -> false), "identity")
    Assert.True(has (function AssignDomain "Sales" -> true | _ -> false), "domain")
    Assert.True(has (function CreateFolder "Bronze/Raw" -> true | _ -> false), "folder")
    Assert.True(has (function CreateShortcut("RawLake", _) -> true | _ -> false), "shortcut")
    Assert.True(has (function PublishEnvironment "SparkEnv" -> true | _ -> false), "env")
    Assert.True(has (function SetSchedule(NotebookItem, "LoadSales", _) -> true | _ -> false), "nb schedule")
    Assert.True(has (function SetSchedule(DataPipelineItem, "Nightly", _) -> true | _ -> false), "pipeline schedule")
    Assert.True(has (function SetRefreshSchedule("Sales", _) -> true | _ -> false), "refresh")
    Assert.True(has (function CreateItem(ReportItem, "SalesReport") -> true | _ -> false), "report")
    Assert.True(has (function ApplyTags _ -> true | _ -> false), "tags")

[<Fact>]
let ``prune deletes undeclared items`` () =
    let observed =
        { ObservedState.empty with
            Workspace = Some { Id = "ws"; DisplayName = "Contoso Full"; CapacityId = Some "cap1" }
            Capacities = [ { Id = "cap1"; DisplayName = "contosof64"; Sku = "F64"; State = "Active" } ]
            Items = [ { Id = "9"; DisplayName = "Stale"; Type = "Notebook" } ] }
    let p = Deploy.plan full observed
    Assert.Contains(DeleteItem("Notebook", "Stale"), p.Steps)

[<Fact>]
let ``validation catches bad role, hierarchy and pipeline references`` () =
    let bad =
        fabric {
            workspace "W"
            pipeline "P" { runNotebook "Ghost" }
            semanticModel "M" {
                table "T" {
                    column "A" Int64
                    hierarchy "H" [ "A"; "Missing" ]
                }
                role "R" { filter "Nope" "TRUE()" }
            }
        }
    let errors = Fabric.validate bad
    Assert.Contains(errors, fun e -> e.Contains "Ghost")
    Assert.Contains(errors, fun e -> e.Contains "Missing")
    Assert.Contains(errors, fun e -> e.Contains "Nope")

[<Fact>]
let ``exportGit writes every new item kind`` () =
    let dir = Path.Combine(Path.GetTempPath(), "fabricdsl-full-" + Guid.NewGuid().ToString "N")
    try
        let files = Fabric.exportGit dir full |> List.map (fun f -> Path.GetRelativePath(dir, f).Replace('\\', '/'))
        let has (prefix: string) = Assert.Contains(files, fun f -> f.StartsWith prefix)
        has "Nightly.DataPipeline/"
        has "SalesReport.Report/"
        has "SparkEnv.Environment/"
        has "Config.VariableLibrary/"
        has "SalesWh.Warehouse/"
        let pipelineJson = File.ReadAllText(Directory.GetFiles(Path.Combine(dir, "Nightly.DataPipeline"), "*.json") |> Array.head)
        Assert.Contains("TridentNotebook", pipelineJson)
        Assert.Contains("LoadSales", File.ReadAllText(Path.Combine(dir, "parameter.yml")) + pipelineJson)
    finally
        if Directory.Exists dir then Directory.Delete(dir, true)

[<Fact>]
let ``REST API pull compiles to PySpark with Key Vault auth and paging`` () =
    let src =
        Api.get "https://api.example.com/v1/orders" "orders"
        |> Api.oauth2 "https://login.example.com/token" "my-client" (Secret.keyVault "https://kv.vault.azure.net/" "api-secret") (Some "orders.read")
        |> Api.query "status" "open"
        |> Api.records "data.items"
        |> Api.nextLink "links.next"
    let code = Spark.compile [ Spark.restApi src; Spark.appendDelta "orders" "raw_orders" ]
    Assert.Contains("notebookutils.credentials.getSecret(\"https://kv.vault.azure.net/\", \"api-secret\")", code)
    Assert.Contains("\"grant_type\": \"client_credentials\"", code)
    Assert.Contains("_fdsl_get(_body, \"links.next\")", code)
    Assert.Contains("_fdsl_get(_body, \"data.items\")", code)
    Assert.Contains("orders = spark.read.json(", code)
    Assert.Contains("_ingested_at", code)
    Assert.Contains(".mode(\"append\")", code)

[<Fact>]
let ``Offset paging, API key and file downloads compile`` () =
    let code =
        Spark.compile
            [ Api.get "https://api.example.com/items" "items"
              |> Api.apiKeyHeader "x-api-key" (Secret.keyVault "https://kv.vault.azure.net/" "key")
              |> Api.offset "offset" "limit" 500
              |> Spark.restApi
              Spark.download "https://example.com/export.csv" "Files/raw/export.csv"
              Spark.readCsvWith [ "delimiter", ";" ] "Files/raw/export.csv" "export"
              Spark.readExcelSheet "Files/raw/budget.xlsx" "FY27" "budget" ]
    Assert.Contains("_params[\"limit\"] = 500", code)
    Assert.Contains("if len(_recs) < 500: break", code)
    Assert.Contains("_headers[\"x-api-key\"] = notebookutils", code)
    Assert.Contains("_dest = \"/lakehouse/default/\" + \"Files/raw/export.csv\"", code)
    Assert.Contains(".option(\"delimiter\", \";\")", code)
    Assert.Contains("sheet_name=\"FY27\"", code)
    Assert.Throws<ArgumentException>(fun () -> Spark.compileStep (Spark.restApi (Api.get "" "x")) |> ignore) |> ignore
