open System.Text

type Tree = Node of Tree option * Tree option

let rec build depth =
    if depth = 0 then Node(None, None)
    else Node(Some(build (depth-1)), Some(build (depth-1)))

let rec check (Node(left, right)) =
    match left, right with
    | Some l, Some r -> 1 + check l + check r
    | _ -> 1

[<EntryPoint>]
let main args =
    Benchmark.text <| fun () ->
        let depth = max 6 (Benchmark.number 10 args)
        let output = StringBuilder()
        Printf.bprintf output "stretch tree of depth %d\t check: %d\n" (depth+1) (check (build (depth+1)))
        let tree = build depth
        for d in 4 .. 2 .. depth do
            let count = 1 <<< (depth - d + 4)
            let mutable total = 0L
            for _ in 1 .. count do total <- total + int64 (check (build d))
            Printf.bprintf output "%d\t trees of depth %d\t check: %d\n" count d total
        Printf.bprintf output "long lived tree of depth %d\t check: %d\n" depth (check tree)
        output.ToString()
