open System.Text

type Filter = { Prime: int; mutable Next: Filter option }

let rec passes stage x =
    match stage with
    | None -> true
    | Some f -> x % f.Prime <> 0 && passes f.Next x

[<EntryPoint>]
let main args =
    Benchmark.text <| fun () ->
        let output = StringBuilder()
        let source = { Prime = 1; Next = None }
        let mutable tail = source
        let mutable candidate = 2
        for _ in 1 .. Benchmark.number 100 args do
            while not (passes source.Next candidate) do candidate <- candidate + 1
            Printf.bprintf output "%d\n" candidate
            let stage = { Prime = candidate; Next = None }
            tail.Next <- Some stage
            tail <- stage
            candidate <- candidate + 1
        output.ToString()
