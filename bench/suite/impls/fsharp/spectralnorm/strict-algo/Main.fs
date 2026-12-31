let mul transpose (x: float[]) =
    Array.init x.Length <| fun i ->
        let mutable sum = 0.0
        for j in 0 .. x.Length - 1 do
            let k = int64 i + int64 j
            let den = k * (k + 1L) / 2L + int64 (if transpose then j else i) + 1L
            sum <- sum + (1.0 / float den) * x[j]
        sum

let ata x = mul false x |> mul true
let dot (x: float[]) y = Array.map2 (*) x y |> Array.sum

[<EntryPoint>]
let main args =
    Benchmark.text <| fun () ->
        let n = Benchmark.number 100 args
        let mutable u = Array.create n 1.0
        let mutable v = Array.zeroCreate n
        for _ in 1 .. 10 do
            v <- ata u
            u <- ata v
        sprintf "%.9f\n" (sqrt (dot u v / dot v v))
