open System.Numerics

let row i (a: float[]) =
    let mutable den = int64 i * (int64 i + 1L) / 2L + int64 i + 1L
    for j in 0 .. a.Length-1 do
        a[j] <- 1.0 / float den
        den <- den + int64 i + int64 j + 1L
    a

let dot (x: float[]) (y: float[]) =
    let mutable sum = 0.0
    for i in 0 .. x.Length-1 do sum <- sum + x[i]*y[i]
    sum

[<EntryPoint>]
let main args =
    Benchmark.text <| fun () ->
        let n = Benchmark.number 100 args
        let matrix =
            if n <= 4096 then Array.init n (fun i -> row i (Array.zeroCreate n))
            else [||]
        let scratch = Array.zeroCreate n
        let step x (output: float[]) =
            System.Array.Clear(output)
            for i in 0 .. n-1 do
                let a = if matrix.Length = 0 then row i scratch else matrix[i]
                // Vectorize across columns, preserving each column's accumulation order.
                let scale = dot a x
                let factor = Vector<float>(scale)
                let mutable j = 0
                while j <= n - Vector<float>.Count do
                    let values = Vector<float>(output, j) + Vector<float>(a, j) * factor
                    values.CopyTo(output, j)
                    j <- j + Vector<float>.Count
                while j < n do
                    output[j] <- output[j] + a[j]*scale
                    j <- j + 1
        let u = Array.create n 1.0
        let v = Array.zeroCreate n
        for _ in 1 .. 10 do
            step u v
            step v u
        sprintf "%.9f\n" (sqrt (dot u v / dot v v))
