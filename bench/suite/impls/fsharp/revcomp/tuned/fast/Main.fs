open System
open System.IO

let newline b = b = 10uy || b = 13uy

[<EntryPoint>]
let main _ =
    use buffer = new MemoryStream()
    Console.OpenStandardInput().CopyTo(buffer)
    let input = buffer.ToArray()
    let table = Array.init 256 byte
    Seq.iter2 (fun c v ->
        table[int c] <- byte v
        table[int (Char.ToLowerInvariant c)] <- byte v)
        "ABCDGHKMNRSTUVWY" "TVGHCDMKNYSAABWR"
    let write (bytes: byte[], count: int) = Console.OpenStandardOutput().Write(bytes, 0, count)
    Benchmark.run write <| fun () ->
        let output = Array.zeroCreate<byte> (input.Length + input.Length/60 + 1)
        let mutable pos = 0
        let mutable start = 0
        while start < input.Length do
            let mutable stop = Array.IndexOf(input, 62uy, start)
            while stop > 0 && not (newline input[stop-1]) do
                stop <- Array.IndexOf(input, 62uy, stop+1)
            if stop < 0 then stop <- input.Length
            let mutable col = 0
            for i in stop-1 .. -1 .. start do
                let b = input[i]
                if not (newline b) then
                    output[pos] <- table[int b]
                    pos <- pos + 1
                    col <- col + 1
                    if col = 60 then
                        output[pos] <- 10uy
                        pos <- pos + 1
                        col <- 0
            if col > 0 then
                output[pos] <- 10uy
                pos <- pos + 1
            start <- stop
            while start < input.Length && not (newline input[start]) do start <- start + 1
            if start < input.Length && input[start] = 13uy then start <- start + 1
            if start < input.Length && input[start] = 10uy then start <- start + 1
            Array.Copy(input, stop, output, pos, start-stop)
            pos <- pos + start-stop
        output, pos
