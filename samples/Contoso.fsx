// Run:  dotnet build src/FabricDsl  then  dotnet fsi samples/Contoso.fsx
#r "../src/FabricDsl/bin/Debug/net10.0/FabricDsl.dll"

open FabricDsl

let sales =
    fabric {
        workspace "Contoso Sales"
        description "Sales analytics, declared in F#."
        capacity "contosof64"
        adminGroup "00000000-0000-0000-0000-000000000001"
        viewerGroup "00000000-0000-0000-0000-000000000002"
        workspaceIdentity
        tags [ "finance"; "gold" ]
        domain "Sales"
        folder "Gold" [ "SalesLake"; "Sales"; "Sales Overview" ]

        lakehouse "SalesLake"
        warehouse "SalesWarehouse"

        environment "SalesSpark" {
            runtime "1.3"
            pip "great-expectations" "1.3.0"
        }

        variables "Config" {
            stringVar "RawPath" "Files/raw"
            valueSet "prod" [ ("RawPath", "abfss://raw@contosoprod.dfs.core.windows.net/") ]
        }

        notebook "LoadSales" {
            lakehouse "SalesLake"
            useEnvironment "SalesSpark"
            Spark.readCsv "Files/raw/orders.csv" "orders"
            Spark.filter "orders" "Amount > 0"
            Spark.writeDelta "orders" "Orders"
            Spark.readCsv "Files/raw/customers.csv" "customers"
            Spark.writeDelta "customers" "Customers"
        }

        // Pull a paged REST API every 6 hours; the secret stays in Key Vault.
        notebook "PullCrmOrders" {
            lakehouse "SalesLake"
            Api.get "https://api.contoso-crm.com/v2/orders" "crm"
            |> Api.bearer (Secret.keyVault "https://contoso-kv.vault.azure.net/" "crm-token")
            |> Api.records "data"
            |> Api.nextLink "paging.next"
            |> Spark.restApi
            Spark.appendDelta "crm" "CrmOrders"
            // Land a partner CSV export, then load it.
            Spark.download "https://partner.example.com/export/prices.csv" "Files/raw/prices.csv"
            Spark.readCsv "Files/raw/prices.csv" "prices"
            Spark.writeDelta "prices" "Prices"
            everyHours 6
        }

        pipeline "Nightly" {
            runNotebook "LoadSales"
            refreshModel "Sales"
            daily [ "02:00" ] |> inTimeZone "Eastern Standard Time"
        }

        semanticModel "Sales" {
            directLake "SalesLake"
            dateTable "Calendar" "Orders.OrderDate"
            dateRange 2022 2027

            table "Orders" {
                column "OrderId" Int64
                column "CustomerId" Int64 |> hidden
                column "OrderDate" DateTime
                column "Amount" Decimal
                measureFormatted "Revenue" "$#,0.00" (Sum "Amount")
                measure "Orders" CountRows
                measure "Revenue YTD" (Ytd "Revenue") |> displayFolder "Time"
                measure "Revenue PY" (PriorYear "Revenue") |> displayFolder "Time"
            }

            table "Customers" {
                column "CustomerId" Int64
                column "Name" String
                column "Region" String
                column "City" String
                hiddenColumn "Email" String
                hierarchy "Geography" [ "Region"; "City" ]
                measure "Customers" CountRows
            }

            relate "Orders.CustomerId" "Customers.CustomerId"

            role "East" {
                filter "Customers" "[Region] = \"East\""
                hideColumn "Customers.Email"
            }
        }

        report "Sales Overview" "Sales" {
            page "Summary" [ card "Orders.Revenue"; barChart "Orders.Revenue" "Customers.Region" ]
        }
    }

printfn "Validation: %A" (Fabric.validate sales)
printfn "%O" (Fabric.planOffline sales)

let out = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "fabricdsl-contoso")
Fabric.exportGit out sales |> ignore
printfn "Exported to %s" out

// Live deployment (needs `az login` or another Azure.Identity credential):
// Fabric.deploy (FabricEnvironment.create "dev" |> FabricEnvironment.withWorkspaceSuffix " [dev]") sales
// Promote through a deployment pipeline:
// Fabric.promote (FabricEnvironment.create "dev") "Contoso Sales" "Development"
