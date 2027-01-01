type Tree = Leaf | Node of Tree * Tree

let rec tree d =
    if d = 0 then Leaf else Node(tree (d-1), tree (d-1))

let rec check = function
    | Leaf -> 1L
    | Node(l, r) -> 1L + check l + check r

[<EntryPoint>]
let main args =
    let n = max 6 (if args.Length = 0 then 10 else int args[0])
    printfn "stretch tree of depth %d\t check: %d" (n+1) (tree (n+1) |> check)
    let kept = tree n
    for d in 4 .. 2 .. n do
        let count = 1L <<< (n-d+4)
        let sum = seq { 1L .. count } |> Seq.sumBy (fun _ -> check (tree d))
        printfn "%d\t trees of depth %d\t check: %d" count d sum
    printfn "long lived tree of depth %d\t check: %d" n (check kept)
    0
