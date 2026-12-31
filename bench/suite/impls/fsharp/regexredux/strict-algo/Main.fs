open System
open System.Text
open System.Text.RegularExpressions

let patterns =
    [| "agggtaaa|tttaccct"; "[cgt]gggtaaa|tttaccc[acg]"; "a[act]ggtaaa|tttacc[agt]t"
       "ag[act]gtaaa|tttac[agt]ct"; "agg[act]taaa|ttta[agt]cct"; "aggg[acg]aaa|ttt[cgt]ccct"
       "agggt[cgt]aa|tt[acg]accct"; "agggta[cgt]a|t[acg]taccct"; "agggtaa[cgt]|[acg]ttaccct" |]

let encode (c: char) = "ACGT".IndexOf(Char.ToUpperInvariant(c))

let variants (dna: string) =
    let table = Array.create 65536 -1
    for word in ["AGGGTAAA"; "TTTACCCT"] do
        let key = Seq.fold (fun a c -> a*4 + encode c) 0 word
        table[key] <- 0
        for i in 0 .. 7 do
            for d in 1 .. 3 do
                table[key ^^^ (d <<< (2*i))] <- if word[0] = 'A' then 8-i else i+1
    let counts = Array.zeroCreate<int> 9
    let ends = Array.zeroCreate<int> 9
    let mutable win = 0
    let mutable valid = 0
    for i in 0 .. dna.Length-1 do
        let code = encode dna[i]
        if code < 0 then valid <- 0
        else
            valid <- valid + 1
            win <- (win * 4 + code) &&& 65535
            let p = table[win]
            if valid >= 8 && p >= 0 && i-7 >= ends[p] then
                counts[p] <- counts[p] + 1
                ends[p] <- i + 1
    counts

[<EntryPoint>]
let main _ =
    let input = Console.In.ReadToEnd()
    Benchmark.text <| fun () ->
        let dna = input.Split('\n') |> Array.filter (fun s -> not (s.StartsWith(">"))) |> String.concat ""
        let counts = variants dna
        let replace pattern (replacement: string) (s: string) =
            Regex.Replace(s, pattern, replacement, RegexOptions.NonBacktracking)
        let final =
            dna |> replace "tHa[Nt]" "<4>"
                |> replace "aND|caN|Ha[DS]|WaS" "<3>"
                |> replace "a[NSt]|BY" "<2>"
                |> replace "<[^>]*>" "|"
                |> replace @"\|[^|]+\|" "-"
        let output = StringBuilder()
        Array.iter2 (Printf.bprintf output "%s %d\n") patterns counts
        Printf.bprintf output "\n%d\n%d\n%d\n" input.Length dna.Length final.Length
        output.ToString()
