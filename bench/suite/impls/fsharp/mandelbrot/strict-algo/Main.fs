open System

let rec inside cr ci zr zi left =
    let rr, ii = zr*zr, zi*zi
    if rr + ii > 4.0 then false
    elif left = 1 then true
    else inside cr ci (rr - ii + cr) ((zr + zr)*zi + ci) (left - 1)

[<EntryPoint>]
let main args =
    let write (rows: ResizeArray<byte[]>) =
        let output = Console.OpenStandardOutput()
        for row in rows do output.Write(row, 0, row.Length)
    Benchmark.run write <| fun () ->
        let n = Benchmark.number 200 args
        let inv = 2.0 / float n
        let stride = int ((int64 n + 7L) / 8L)
        let header = Text.Encoding.ASCII.GetBytes(sprintf "P4\n%d %d\n" n n)
        let rows = ResizeArray<byte[]>()
        rows.Add(header)
        for y in 0 .. n-1 do
            let row = Array.zeroCreate<byte> stride
            let ci = float y * inv - 1.0
            for x in 0 .. n-1 do
                let cr = float x * inv - 1.5
                if inside cr ci cr ci 50 then
                    let i = x / 8
                    row[i] <- row[i] ||| (128uy >>> (x % 8))
            rows.Add(row)
        rows
