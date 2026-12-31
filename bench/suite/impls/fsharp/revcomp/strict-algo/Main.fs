open System
open System.IO

[<EntryPoint>]
let main _ =
    use buffer = new MemoryStream()
    Console.OpenStandardInput().CopyTo(buffer)
    let input = buffer.ToArray()
    let write (bytes: byte[]) = Console.OpenStandardOutput().Write(bytes, 0, bytes.Length)
    Benchmark.run write <| fun () ->
        use output = new MemoryStream(input.Length)
        let bases = ResizeArray<byte>()
        let table = Array.init 256 byte
        Seq.iter2 (fun c v ->
            table[int c] <- byte v
            table[int (Char.ToLowerInvariant c)] <- byte v)
            "ABCDGHKMNRSTUVWY" "TVGHCDMKNYSAABWR"
        let flush () =
            for i in 0 .. bases.Count-1 do
                output.WriteByte(bases[bases.Count - i - 1])
                if i % 60 = 59 || i+1 = bases.Count then output.WriteByte(10uy)
            bases.Clear()
        let mutable pos = 0
        while pos < input.Length do
            let start = pos
            while pos < input.Length && input[pos] <> 10uy && input[pos] <> 13uy do
                pos <- pos + 1
            let stop = pos
            if pos < input.Length && input[pos] = 13uy then pos <- pos + 1
            if pos < input.Length && input[pos] = 10uy then pos <- pos + 1
            if input[start] = byte '>' then
                flush ()
                output.Write(input, start, pos - start)
            else
                for i in start .. stop-1 do bases.Add(table[int input[i]])
        flush ()
        output.ToArray()
