open System

[<EntryPoint>]
let main args =
    Benchmark.text <| fun () ->
        let n = Benchmark.number 7 args
        let perm = Array.init n id
        let work = Array.zeroCreate<int> n
        let counts = Array.zeroCreate<int> n
        let rec rotate r =
            if r = n then false
            else
                let first = perm[0]
                Array.Copy(perm, 1, perm, 0, r)
                perm[r] <- first
                counts[r] <- counts[r] + 1
                if counts[r] <= r then true
                else
                    counts[r] <- 0
                    rotate (r + 1)
        let mutable total = 0
        let mutable sign = 1
        let mutable best = 0
        let mutable more = true
        while more do
            Array.Copy(perm, work, n)
            let mutable flips = 0
            while work[0] <> 0 do
                Array.Reverse(work, 0, work[0] + 1)
                flips <- flips + 1
            total <- total + sign * flips
            sign <- -sign
            best <- max best flips
            more <- rotate 1
        sprintf "%d\nPfannkuchen(%d) = %d\n" total n best
