open System.Text

let alu =
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

[<EntryPoint>]
let main args =
    let write (chunks: ResizeArray<string>) =
        for s in chunks do System.Console.Write(s)
    Benchmark.run write <| fun () ->
        let n = if args.Length = 0 then 1000L else int64 args[0]
        let chunks = ResizeArray<string>()
        let output = StringBuilder()
        let mutable seed = 42
        let emit count (next: int64 -> char) =
            for i in 0L .. count-1L do
                output.Append(next i) |> ignore
                if i % 60L = 59L || i+1L = count then output.Append('\n') |> ignore
                if output.Length >= 65536 || i+1L = count then
                    chunks.Add(output.ToString())
                    output.Clear() |> ignore
        let random count (letters: string) probs =
            let cumulative = Array.scan (+) 0.0 probs
            emit count <| fun _ ->
                seed <- (seed * 3877 + 29573) % 139968
                let r = float seed / 139968.0
                let mutable j = 0
                while r >= cumulative[j+1] do j <- j + 1
                letters[j]
        output.AppendLine(">ONE Homo sapiens alu") |> ignore
        emit (2L * n) (fun i -> alu[int (i % int64 alu.Length)])
        output.AppendLine(">TWO IUB ambiguity codes") |> ignore
        random (3L * n) "acgtBDHKMNRSVWY" (Array.append [|0.27; 0.12; 0.12; 0.27|] (Array.create 11 0.02))
        output.AppendLine(">THREE Homo sapiens frequency") |> ignore
        random (5L * n) "acgt" [|0.3029549426680; 0.1979883004921; 0.1975473066391; 0.3015094502008|]
        chunks
