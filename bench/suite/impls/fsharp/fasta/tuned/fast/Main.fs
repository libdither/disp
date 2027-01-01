open System

let alu =
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"


let modulus = 139968

let table (letters: string) (probabilities: float[]) =
    let lut = Array.zeroCreate<byte> modulus
    let mutable start = 0
    let mutable limit = 0.0
    for i in 0 .. letters.Length-1 do
        limit <- limit + probabilities[i]
        let stop = min modulus (int (ceil (limit * float modulus)))
        Array.Fill(lut, byte letters[i], start, stop-start)
        start <- stop
    lut

let iub = table "acgtBDHKMNRSVWY" (Array.append [|0.27; 0.12; 0.12; 0.27|] (Array.create 11 0.02))
let human = table "acgt" [|0.302954942668; 0.1979883004921; 0.1975473066391; 0.3015094502008|]

[<EntryPoint>]
let main args =
    let n = if args.Length = 0 then 1000L else int64 args[0]
    let write (chunks: ResizeArray<byte[]>) =
        let output = Console.OpenStandardOutput()
        for chunk in chunks do output.Write(chunk)
    Benchmark.run write <| fun () ->
        let chunks = ResizeArray<byte[]>()
        // Generate at most one full period of the linear congruential generator.
        let period = int (min (8L*n) (int64 modulus))
        let mutable seed = 42
        let states = Array.init period (fun _ ->
            seed <- (seed*3877 + 29573) % modulus
            seed)
        let random count start (lut: byte[]) =
            Array.init (int (min count (int64 period))) (fun i ->
                lut[states[int ((start + int64 i) % int64 period)]])
        let emit (header: string) count (bases: byte[]) =
            chunks.Add(Text.Encoding.ASCII.GetBytes(header))
            let padded = Array.append bases bases[..min 59 (bases.Length-1)]
            let mutable offset = 0
            let mutable left = count
            while left > 0L do
                let length = int (min left (60L*4096L))
                let chunk = Array.zeroCreate<byte> (length + (length+59)/60)
                let mutable pos = 0
                while pos < chunk.Length do
                    let width = min 60 (chunk.Length-pos-1)
                    Array.Copy(padded, offset, chunk, pos, width)
                    offset <- (offset + width) % bases.Length
                    pos <- pos + width
                    chunk[pos] <- 10uy
                    pos <- pos + 1
                chunks.Add(chunk)
                left <- left - int64 length
        emit ">ONE Homo sapiens alu\n" (2L*n) (Text.Encoding.ASCII.GetBytes(alu))
        emit ">TWO IUB ambiguity codes\n" (3L*n) (random (3L*n) 0L iub)
        emit ">THREE Homo sapiens frequency\n" (5L*n) (random (5L*n) (3L*n) human)
        chunks
