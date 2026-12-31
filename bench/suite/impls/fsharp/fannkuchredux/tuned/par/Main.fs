// Each rotation owns (n-1)! permutations and its own work buffers.
let block n offset =
    let p = Array.init n (fun i -> (i + offset) % n)
    let count = Array.zeroCreate<int> n
    let work = Array.zeroCreate<int> n
    let mutable sum = 0L
    let mutable best = 0
    let mutable sign = if n = 2 && offset = 1 then -1L else 1L
    let mutable more = true
    while more do
        let mutable k = p[0]
        if k <> 0 then
            let mutable flips = 1
            if p[k] <> 0 then
                System.Array.Copy(p, work, n)
                while work[k] <> 0 do
                    let next = work[k]
                    work[k] <- k
                    System.Array.Reverse(work, 1, k-1)
                    k <- next
                    flips <- flips + 1
            sum <- sum + sign * int64 flips
            best <- max best flips
        sign <- -sign
        let mutable r = 1
        more <- false
        while not more && r < n-1 do
            let first = p[0]
            for i in 0 .. r-1 do p[i] <- p[i+1]
            p[r] <- first
            count[r] <- count[r] + 1
            if count[r] <= r then more <- true
            else
                count[r] <- 0
                r <- r + 1
    sum, best

[<EntryPoint>]
let main args =
    Benchmark.text <| fun () ->
        let n = Benchmark.number 7 args
        let results = Array.Parallel.init n (block n)
        let sum = results |> Array.sumBy fst
        let best = results |> Array.fold (fun m (_, flips) -> max m flips) 0
        $"{sum}\nPfannkuchen({n}) = {best}\n"
