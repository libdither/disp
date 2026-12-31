module Benchmark

open System
open System.Diagnostics

let run write solve =
    let iters =
        match Int32.TryParse(Environment.GetEnvironmentVariable("BENCH_ITERS")) with
        | true, n -> n
        | _ -> 0
    for i in 1 .. max 1 iters do
        let start = Stopwatch.GetTimestamp()
        let result = solve ()
        if iters > 0 then
            let elapsed = Stopwatch.GetElapsedTime(start)
            eprintfn "ITER_NS %d" (elapsed.Ticks * 100L)
        if i >= iters then write result
    0

let text solve = run (fun (s: string) -> Console.Write(s)) solve
let number fallback (args: string[]) = if args.Length = 0 then fallback else int args[0]
