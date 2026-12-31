open System
open System.Text
open System.Text.RegularExpressions

[<EntryPoint>]
let main _ =
    use reader = new IO.StreamReader(Console.OpenStandardInput(), Encoding.Latin1, false)
    use output = new IO.StreamWriter(Console.OpenStandardOutput(), Encoding.Latin1)
    let table = Seq.zip "ABCDGHKMNRSTUVWY" "TVGHCDMKNYSAABWR" |> Map.ofSeq
    let mutable bases: char list = []
    let flush () =
        for line in List.chunkBySize 60 bases do
            output.WriteLine(Array.ofList line : char[])
        bases <- []
    for m in Regex.Matches(reader.ReadToEnd(), @"[^\r\n]*(?:\r\n?|\n|$)") do
        if m.Value.StartsWith(">") then
            flush ()
            output.Write(m.Value)
        else
            for c in m.Value.TrimEnd('\r', '\n') do
                let v = Map.tryFind (Char.ToUpperInvariant c) table
                bases <- Option.defaultValue c v :: bases
    flush ()
    0
