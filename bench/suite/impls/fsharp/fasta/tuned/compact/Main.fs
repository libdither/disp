let alu =
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"


[<EntryPoint>]
let main args =
    let n = if args.Length = 0 then 1000L else int64 args[0]
    use output = new System.IO.StreamWriter(System.Console.OpenStandardOutput())
    let emit count (baseAt: int64 -> char) =
        for i in 0L .. count-1L do
            output.Write(baseAt i)
            if i % 60L = 59L || i+1L = count then output.WriteLine()
    let mutable seed = 42
    let random count (letters: string) probs =
        let limits = Array.scan (+) 0.0 probs
        emit count <| fun _ ->
            seed <- (seed*3877 + 29573) % 139968
            let i = Array.findIndex (fun p -> p > float seed / 139968.0) limits
            letters[i-1]
    output.WriteLine(">ONE Homo sapiens alu")
    emit (2L*n) (fun i -> alu[int (i % int64 alu.Length)])
    output.WriteLine(">TWO IUB ambiguity codes")
    random (3L*n) "acgtBDHKMNRSVWY" (Array.append [|0.27; 0.12; 0.12; 0.27|] (Array.create 11 0.02))
    output.WriteLine(">THREE Homo sapiens frequency")
    random (5L*n) "acgt" [|0.302954942668; 0.1979883004921; 0.1975473066391; 0.3015094502008|]
    0
