[<EntryPoint>]
let main args =
    let n = if args.Length = 0 then 7 else int args[0]
    let p = Array.init n id
    let mutable sum = 0L
    let mutable best = 0
    let mutable sign = 1L
    let rec visit size =
        if size > 1 then
            for _ in 1 .. size do
                visit (size-1)
                let first = p[0]
                System.Array.Copy(p, 1, p, 0, size-1)
                p[size-1] <- first
        else
            let work = Array.copy p
            let mutable flips = 0
            while n > 0 && work[0] <> 0 do
                System.Array.Reverse(work, 0, work[0]+1)
                flips <- flips + 1
            sum <- sum + sign * int64 flips
            sign <- -sign
            best <- max best flips
    visit n
    printfn "%d\nPfannkuchen(%d) = %d" sum n best
    0
