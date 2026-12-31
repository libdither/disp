let mul transpose (x: float[]) =
    Array.init x.Length <| fun i ->
        let mutable sum = 0.0
        for j in 0 .. x.Length-1 do
            let k = int64 i + int64 j
            let d = k*(k+1L)/2L + int64 (if transpose then j else i) + 1L
            sum <- sum + 1.0 / float d * x[j]
        sum

let step = mul false >> mul true
let dot (x: float[]) y = Array.map2 (*) x y |> Array.sum

[<EntryPoint>]
let main args =
    let n = if args.Length = 0 then 100 else int args[0]
    let mutable u = Array.create n 1.0
    let mutable v = u
    for _ in 1 .. 10 do
        v <- step u
        u <- step v
    printfn "%.9f" (sqrt (dot u v / dot v v))
    0
