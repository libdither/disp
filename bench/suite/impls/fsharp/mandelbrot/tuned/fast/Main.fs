open System

let inside x y =
    let yy = y*y
    let q = (x-0.25)*(x-0.25) + yy
    if q*(q+x-0.25) < 0.25*yy || (x+1.0)*(x+1.0) + yy < 0.0625 then true
    else
        let mutable a = x
        let mutable b = y
        let mutable left = 50
        while left > 0 && a*a + b*b <= 4.0 do
            let next = a*a - b*b + x
            b <- (a+a)*b + y
            a <- next
            left <- left - 1
        left = 0

[<EntryPoint>]
let main args =
    let write (bytes: byte[]) = Console.OpenStandardOutput().Write(bytes)
    Benchmark.run write <| fun () ->
        let n = Benchmark.number 200 args
        let scale = 2.0 / float n
        let stride = (n+7)/8
        let header = Text.Encoding.ASCII.GetBytes($"P4\n{n} {n}\n")
        let bytes = Array.zeroCreate<byte> (header.Length + stride*n)
        Array.Copy(header, bytes, header.Length)
        let real = Array.init n (fun x -> float x * scale - 1.5)
        for y in 0 .. n-1 do
            let ci = float y * scale - 1.0
            let offset = header.Length + y*stride
            let mirror = n-y
            if mirror < y && float mirror * scale - 1.0 = -ci then
                Array.Copy(bytes, header.Length + mirror*stride, bytes, offset, stride)
            else
                for x in 0 .. n-1 do
                    if inside real[x] ci then
                        let i = offset + x/8
                        bytes[i] <- bytes[i] ||| (128uy >>> (x%8))
        bytes
