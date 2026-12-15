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

        lakehouse "SalesLake"

        notebook "LoadSales" {
            lakehouse "SalesLake"
            Spark.readCsv "Files/raw/orders.csv" "orders"
            Spark.filter "orders" "Amount > 0"
            Spark.writeDelta "orders" "Orders"
            Spark.readCsv "Files/raw/customers.csv" "customers"
            Spark.writeDelta "customers" "Customers"
        }

        semanticModel "Sales" {
            directLake "SalesLake"
            dateTable "Calendar" "Orders.OrderDate"
            dateRange 2022 2027

            table "Orders" {
                column "OrderId" Int64
                column "CustomerId" Int64
                column "OrderDate" DateTime
                column "Amount" Decimal
                measureFormatted "Revenue" "$#,0.00" (Sum "Amount")
                measure "Orders" CountRows
            }

            table "Customers" {
                column "CustomerId" Int64
                column "Name" String
                column "Region" String
                measure "Customers" CountRows
            }

            relate "Orders.CustomerId" "Customers.CustomerId"
        }
    }

printfn "Validation: %A" (Fabric.validate sales)
printfn "%O" (Fabric.planOffline sales)

let out = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "fabricdsl-contoso")
Fabric.exportGit out sales
printfn "Exported to %s" out

// Live deployment (needs `az login` or another Azure.Identity credential):
// Fabric.deploy (FabricEnvironment.create "dev" |> FabricEnvironment.withWorkspaceSuffix " [dev]") sales
