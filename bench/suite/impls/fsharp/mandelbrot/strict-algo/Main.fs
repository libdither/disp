open System

let rec inside cr ci zr zi left =
    let rr, ii = zr*zr, zi*zi
    if rr + ii > 4.0 then false
    elif left = 1 then true
    else inside cr ci (rr - ii + cr) ((zr + zr)*zi + ci) (left - 1)

[<EntryPoint>]
let main args =
    let write (bytes: byte[]) = Console.OpenStandardOutput().Write(bytes, 0, bytes.Length)
    Benchmark.run write <| fun () ->
        let n = Benchmark.number 200 args
        let inv = 2.0 / float n
        let stride = (n + 7) / 8
        let header = Text.Encoding.ASCII.GetBytes(sprintf "P4\n%d %d\n" n n)
        let output = Array.zeroCreate<byte> (header.Length + stride * n)
        header.CopyTo(output, 0)
        for y in 0 .. n-1 do
            let ci = float y * inv - 1.0
            for x in 0 .. n-1 do
                let cr = float x * inv - 1.5
                if inside cr ci cr ci 50 then
                    let i = header.Length + y*stride + x/8
                    output[i] <- output[i] ||| (128uy >>> (x % 8))
        output
