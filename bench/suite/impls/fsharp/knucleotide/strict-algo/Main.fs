open System
open System.Text
open System.Collections.Generic

let bases = "ACGT"
let encode (c: char) = bases.IndexOf(Char.ToUpperInvariant(c))

[<EntryPoint>]
let main _ =
    let input = Console.In.ReadToEnd()
    Benchmark.text <| fun () ->
        let dna =
            input.Split('\n')
            |> Seq.skipWhile (fun s -> not (s.StartsWith(">THREE")))
            |> Seq.skip 1
            |> Seq.takeWhile (fun s -> not (s.StartsWith(">")))
            |> Seq.map (fun s -> s.Trim())
            |> String.concat ""
        let codes = Array.init dna.Length (fun i -> byte (encode dna[i]))
        let output = StringBuilder()
        for k in 1 .. 2 do
            let counts = Array.zeroCreate<int> (1 <<< (2*k))
            let mutable key = 0
            for i in 0 .. codes.Length-1 do
                key <- (key * 4 + int codes[i]) &&& (counts.Length-1)
                if i+1 >= k then counts[key] <- counts[key] + 1
            let total = int64 (max 1 (codes.Length-k+1))
            for idx in [0 .. counts.Length-1] |> List.sortBy (fun i -> -counts[i], i) do
                let pct = (200000L * int64 counts[idx] + total) / (2L*total)
                if k = 2 then output.Append(bases[idx/4]) |> ignore
                Printf.bprintf output "%c %d.%03d\n" bases[idx%4] (pct/1000L) (pct%1000L)
            output.AppendLine() |> ignore
        for query in ["GGT"; "GGTA"; "GGTATT"; "GGTATTTTAATT"; "GGTATTTTAATTTATAGT"] do
            let key = Seq.fold (fun a c -> a*4UL + uint64 (encode c)) 0UL query
            let mask = (1UL <<< (2*query.Length)) - 1UL
            let counts = Dictionary<uint64, int>()
            let mutable win = 0UL
            for i in 0 .. codes.Length-1 do
                win <- (win * 4UL + uint64 codes[i]) &&& mask
                if i+1 >= query.Length then counts[win] <- snd (counts.TryGetValue(win)) + 1
            Printf.bprintf output "%d\t%s\n" (snd (counts.TryGetValue(key))) query
        output.ToString()
