open System.Text

// A node points to two adjacent children, or zero for a leaf.
type Arena(depth) =
    let child = Array.zeroCreate<int> (Checked.int ((2L <<< depth) - 1L))
    let mutable next = 1
    let rec build i d =
        if d = 0 then child[i] <- 0
        else
            let left = next
            next <- next + 2
            child[i] <- left
            build left (d-1)
            build (left+1) (d-1)
    let rec check i =
        let left = child[i]
        if left = 0 then 1L else 1L + check left + check (left+1)
    member _.Build d =
        next <- 1
        build 0 d
    member _.Check() = check 0

[<EntryPoint>]
let main args =
    Benchmark.text <| fun () ->
        let n = max 6 (Benchmark.number 10 args)
        let output = StringBuilder()
        let stretch = Arena(n+1)
        stretch.Build (n+1)
        output.AppendLine($"stretch tree of depth {n+1}\t check: {stretch.Check()}") |> ignore
        let kept = Arena(n)
        kept.Build n
        let scratch = Arena(n)
        for d in 4 .. 2 .. n do
            let count = 1L <<< (n-d+4)
            let mutable total = 0L
            for _ in 1L .. count do
                scratch.Build d
                total <- total + scratch.Check()
            output.AppendLine($"{count}\t trees of depth {d}\t check: {total}") |> ignore
        output.AppendLine($"long lived tree of depth {n}\t check: {kept.Check()}") |> ignore
        output.ToString()
