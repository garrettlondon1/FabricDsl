namespace FabricDsl

/// A tiny typed pipeline language that compiles to PySpark notebook cells.
/// It covers the "land data into Delta tables" path; use `Spark.python` for anything else.
type SparkStep =
    | ReadCsv of path: string * into: string
    | ReadParquet of path: string * into: string
    | ReadTable of table: string * into: string
    | Filter of df: string * condition: string
    | Select of df: string * columns: string list
    | WithColumn of df: string * name: string * expression: string
    | Join of left: string * right: string * on: string list * how: string * into: string
    | WriteDelta of df: string * table: string * overwrite: bool
    | Python of code: string

module Spark =

    let private py (s: string) = "\"" + s.Replace("\\", "\\\\").Replace("\"", "\\\"") + "\""
    let private pyList (xs: string list) = "[" + (xs |> List.map py |> String.concat ", ") + "]"

    /// Compile one step to PySpark source.
    let compileStep =
        function
        | ReadCsv(path, into) ->
            $"{into} = spark.read.option(\"header\", True).option(\"inferSchema\", True).csv({py path})"
        | ReadParquet(path, into) -> $"{into} = spark.read.parquet({py path})"
        | ReadTable(table, into) -> $"{into} = spark.read.table({py table})"
        | Filter(df, cond) -> $"{df} = {df}.filter({py cond})"
        | Select(df, cols) -> $"{df} = {df}.select(*{pyList cols})"
        | WithColumn(df, name, expr) -> $"{df} = {df}.withColumn({py name}, F.expr({py expr}))"
        | Join(l, r, on, how, into) -> $"{into} = {l}.join({r}, on={pyList on}, how={py how})"
        | WriteDelta(df, table, overwrite) ->
            let mode = if overwrite then "overwrite" else "append"
            $"{df}.write.format(\"delta\").mode({py mode}).option(\"overwriteSchema\", True).saveAsTable({py table})"
        | Python code -> code

    /// Compile a pipeline into a single notebook cell.
    let compile (steps: SparkStep list) =
        "from pyspark.sql import functions as F\n\n"
        + (steps |> List.map compileStep |> String.concat "\n")

    // Friendly constructors for use inside the `notebook` builder.
    let readCsv path into = ReadCsv(path, into)
    let readParquet path into = ReadParquet(path, into)
    let readTable table into = ReadTable(table, into)
    let filter df condition = Filter(df, condition)
    let select df columns = Select(df, columns)
    let withColumn df name expression = WithColumn(df, name, expression)
    let join left right on into = Join(left, right, on, "inner", into)
    let leftJoin left right on into = Join(left, right, on, "left", into)
    let writeDelta df table = WriteDelta(df, table, true)
    let appendDelta df table = WriteDelta(df, table, false)
    let python code = Python code
