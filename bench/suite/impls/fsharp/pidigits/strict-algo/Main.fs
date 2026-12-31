open System.Text

[<EntryPoint>]
let main args =
    Benchmark.text <| fun () ->
        let n = Benchmark.number 30 args
        let output = StringBuilder()
        let mutable acc = 0I
        let mutable num = 1I
        let mutable den = 1I
        let mutable k = 0I
        let mutable count = 0
        while count < n do
            k <- k + 1I
            let factor = 2I*k + 1I
            acc <- (acc + 2I*num) * factor
            den <- den * factor
            num <- num * k
            if acc >= num then
                let digit = (3I*num + acc) / den
                if digit = (4I*num + acc) / den then
                    count <- count + 1
                    output.Append(int digit) |> ignore
                    if count % 10 = 0 || count = n then
                        Printf.bprintf output "%s\t:%d\n" (String.replicate ((10 - count % 10) % 10) " ") count
                    acc <- (acc - den*digit) * 10I
                    num <- num * 10I
        output.ToString()
