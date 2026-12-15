// Bundles a Swagger 2.0 spec with external "$ref": "file.json#/definitions/X" refs into one self-contained file.
// Usage: dotnet fsi specs/bundle.fsx <input swagger.json> <output.json>
open System
open System.IO
open System.Collections.Generic
open System.Text.Json
open System.Text.Json.Nodes

let args = fsi.CommandLineArgs |> Array.skip 1
let input = Path.GetFullPath args.[0]
let output = Path.GetFullPath args.[1]

let cache = Dictionary<string, JsonObject>(StringComparer.OrdinalIgnoreCase)
let load (path: string) =
    match cache.TryGetValue path with
    | true, d -> d
    | _ ->
        let d = JsonNode.Parse(File.ReadAllText path).AsObject()
        cache.[path] <- d
        d

let root = load input
let rootDefs =
    match root.["definitions"] with
    | :? JsonObject as o -> o
    | _ -> let o = JsonObject() in root.["definitions"] <- o; o

// (absolute file, definition name) -> name in bundled root
let assigned = Dictionary<string * string, string>()
for kv in rootDefs do assigned.[(input, kv.Key)] <- kv.Key
let pending = Queue<string * string>()

let nameFor (file: string) (def: string) =
    let key = (file, def)
    match assigned.TryGetValue key with
    | true, n -> n
    | _ ->
        let taken = HashSet(assigned.Values, StringComparer.Ordinal)
        let stem = Path.GetFileNameWithoutExtension(file)
        let mutable n = def
        if taken.Contains n then n <- def + "_" + stem
        let mutable i = 2
        while taken.Contains n do
            n <- sprintf "%s_%s%d" def stem i
            i <- i + 1
        assigned.[key] <- n
        pending.Enqueue key
        n

let rec rewrite (baseFile: string) (node: JsonNode) =
    match node with
    | :? JsonObject as o ->
        o.Remove("x-ms-examples") |> ignore
        // Upstream typo: "Enum" instead of "enum" (platform/definitions/platform.json OneLakeDiagnosticSettings*).
        match o.["Enum"] with
        | null -> ()
        | e when not (o.ContainsKey "enum") ->
            o.Remove("Enum") |> ignore
            o.["enum"] <- e
        | _ -> ()
        match o.["$ref"] with
        | :? JsonValue as v ->
            let r = v.GetValue<string>()
            let hash = r.IndexOf '#'
            let filePart, ptr = if hash < 0 then r, "" else r.Substring(0, hash), r.Substring(hash + 1)
            let file = if filePart = "" then baseFile else Path.GetFullPath(Path.Combine(Path.GetDirectoryName baseFile, filePart))
            if not (ptr.StartsWith "/definitions/") then failwithf "Unsupported ref %s in %s" r baseFile
            let def = ptr.Substring("/definitions/".Length)
            o.["$ref"] <- JsonValue.Create("#/definitions/" + nameFor file def)
        | _ -> ()
        for kv in List.ofSeq o do
            if kv.Key <> "$ref" && not (isNull kv.Value) then rewrite baseFile kv.Value
    | :? JsonArray as a ->
        for item in a do
            if not (isNull item) then rewrite baseFile item
    | _ -> ()

rewrite input root
while pending.Count > 0 do
    let (file, def) = pending.Dequeue()
    let src = load file
    let node = src.["definitions"].[def]
    if isNull node then failwithf "Missing definition %s in %s" def file
    let copy = node.DeepClone()
    rewrite file copy
    rootDefs.[assigned.[(file, def)]] <- copy

Directory.CreateDirectory(Path.GetDirectoryName output) |> ignore
File.WriteAllText(output, root.ToJsonString(JsonSerializerOptions(WriteIndented = true)))
let renamed = assigned |> Seq.filter (fun kv -> fst kv.Key <> input && kv.Value <> snd kv.Key) |> Seq.length
printfn "Wrote %s: %d definitions (%d renamed for collisions)" output rootDefs.Count renamed
