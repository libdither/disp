open System.Collections.Generic

[<EntryPoint>]
let main args =
    Benchmark.text <| fun () ->
        let order = LinkedList<int>()
        let nodes = Dictionary<int, LinkedListNode<int>>()
        let values = Array.zeroCreate<uint64> 512
        let mutable state = 0x123456789abcdef0UL
        let mutable checksum = 0xcbf29ce484222325UL
        let mutable hits = 0
        let mutable misses = 0
        let mutable evictions = 0
        let mix v = checksum <- (checksum ^^^ v) * 1099511628211UL
        let promote (node: LinkedListNode<int>) =
            order.Remove(node)
            order.AddFirst(node)
        for step in 0 .. Benchmark.number 2000 args - 1 do
            state <- state * 6364136223846793005UL + 1442695040888963407UL
            let key = int ((state >>> 16) &&& 511UL)
            let get = (state >>> 32) % 10UL < 6UL
            match nodes.TryGetValue(key) with
            | true, node ->
                promote node
                if get then
                    hits <- hits + 1
                    mix values[key]
            | _ when get ->
                misses <- misses + 1
                mix (uint64 key + 1UL)
            | _ ->
                if nodes.Count = 256 then
                    nodes.Remove(order.Last.Value) |> ignore
                    order.RemoveLast()
                    evictions <- evictions + 1
                nodes[key] <- order.AddFirst(key)
            if not get then values[key] <- ((state >>> 8) ^^^ uint64 step) &&& 0xffffffffUL
        for key in order do mix ((uint64 key <<< 32) ||| values[key])
        sprintf "%d %d %d %d %016x\n" hits misses evictions nodes.Count checksum
