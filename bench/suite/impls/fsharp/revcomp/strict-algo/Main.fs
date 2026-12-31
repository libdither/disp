open System
open System.Text

[<EntryPoint>]
let main _ =
    let input = Console.In.ReadToEnd()
    Benchmark.text <| fun () ->
        let output = StringBuilder()
        let bases = StringBuilder()
        let table = Array.zeroCreate<char> 128
        Seq.iter2 (fun c v -> table[int c] <- v) "ABCDGHKMNRSTUVWY" "TVGHCDMKNYSAABWR"
        let flush () =
            for i in 0 .. bases.Length-1 do
                let c = Char.ToUpperInvariant(bases[bases.Length - i - 1])
                output.Append(table[int c]) |> ignore
                if i % 60 = 59 || i+1 = bases.Length then output.Append('\n') |> ignore
            bases.Clear() |> ignore
        for raw in input.Split('\n') do
            let line = raw.TrimEnd('\r')
            if line.StartsWith(">") then
                flush ()
                output.AppendLine(line) |> ignore
            else bases.Append(line) |> ignore
        flush ()
        output.ToString()
