open System
open System.Text

type Json =
    | Null
    | Bool of bool
    | Number of int64
    | Str of string
    | Arr of Json list
    | Obj of (string * Json) list

let generate n =
    let output = StringBuilder("{\"items\":[")
    for i in 0 .. n-1 do
        if i > 0 then output.Append(',') |> ignore
        let opt = if i%5 = 0 then "null" else string ((i*17+3)%1000)
        Printf.bprintf output """{"id":%d,"active":%b,"name":"item_%d","tags":[%d,%d,%d],"meta":{"score":%d,"opt":%s}}"""
            i (i%2 = 0) i (i%7) ((i+1)%7) ((i+2)%7) ((i*37+11)%10000) opt
    Printf.bprintf output """],"count":%d}""" n
    output.ToString()

// The generated strings are ASCII and contain no escapes.
let parse (s: string) =
    let mutable i = 0
    let expect c =
        if s[i] <> c then failwith "unexpected character"
        i <- i + 1
    let quoted () =
        expect '"'
        let start = i
        i <- s.IndexOf('"', i)
        let text = s.Substring(start, i-start)
        expect '"'
        text
    let items closing read =
        i <- i + 1
        let mutable values = []
        while s[i] <> closing do
            if not values.IsEmpty then expect ','
            values <- read () :: values
        expect closing
        List.rev values
    let rec value () =
        match s[i] with
        | '{' ->
            Obj(items '}' (fun () ->
                let key = quoted ()
                expect ':'
                key, value ()))
        | '[' -> Arr(items ']' value)
        | '"' -> Str(quoted ())
        | 'n' -> i <- i+4; Null
        | 't' -> i <- i+4; Bool true
        | 'f' -> i <- i+5; Bool false
        | _ ->
            let start = i
            while Char.IsDigit(s[i]) do i <- i+1
            Number(int64 (s.Substring(start, i-start)))
    value ()

let rec serialize = function
    | Null -> "null"
    | Bool b -> if b then "true" else "false"
    | Number n -> string n
    | Str s -> "\"" + s + "\""
    | Arr xs -> "[" + (xs |> List.map serialize |> String.concat ",") + "]"
    | Obj xs ->
        let field (key, v) = "\"" + key + "\":" + serialize v
        "{" + (xs |> List.map field |> String.concat ",") + "}"

let rec walk (count, sum) node =
    let acc = count + 1, sum
    match node with
    | Number n -> count + 1, sum + n
    | Arr xs -> List.fold walk acc xs
    | Obj xs -> List.fold (fun a (_, v) -> walk a v) acc xs
    | _ -> acc

[<EntryPoint>]
let main args =
    Benchmark.text <| fun () ->
        let input = generate (Benchmark.number 50 args)
        let tree = parse input
        let count, sum = walk (0, 0L) tree
        let text = serialize tree
        if text <> input then failwith "roundtrip mismatch"
        let hash = Seq.fold (fun h c -> (h ^^^ uint64 c) * 1099511628211UL) 0xcbf29ce484222325UL text
        sprintf "%d %d %d %016x\n" text.Length count sum hash
