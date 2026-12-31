open System.Text

let alu =
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

[<EntryPoint>]
let main args =
    Benchmark.text <| fun () ->
        let n = Benchmark.number 1000 args
        let output = StringBuilder()
        let mutable seed = 42
        let emit count (next: int -> char) =
            for i in 0 .. count-1 do
                output.Append(next i) |> ignore
                if i % 60 = 59 || i+1 = count then output.Append('\n') |> ignore
        let random count (letters: string) probs =
            let cumulative = Array.scan (+) 0.0 probs
            emit count <| fun _ ->
                seed <- (seed * 3877 + 29573) % 139968
                let r = float seed / 139968.0
                let mutable j = 0
                while r >= cumulative[j+1] do j <- j + 1
                letters[j]
        output.AppendLine(">ONE Homo sapiens alu") |> ignore
        emit (2*n) (fun i -> alu[i % alu.Length])
        output.AppendLine(">TWO IUB ambiguity codes") |> ignore
        random (3*n) "acgtBDHKMNRSVWY" (Array.append [|0.27; 0.12; 0.12; 0.27|] (Array.create 11 0.02))
        output.AppendLine(">THREE Homo sapiens frequency") |> ignore
        random (5*n) "acgt" [|0.3029549426680; 0.1979883004921; 0.1975473066391; 0.3015094502008|]
        output.ToString()
