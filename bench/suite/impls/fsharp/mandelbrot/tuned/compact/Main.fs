let rec inside x y a b left =
    if a*a + b*b > 4.0 then false
    elif left = 1 then true
    else inside x y (a*a - b*b + x) (2.0*a*b + y) (left-1)

[<EntryPoint>]
let main args =
    let n = if args.Length = 0 then 200 else int args[0]
    let scale = 2.0 / float n
    use output = System.Console.OpenStandardOutput()
    output.Write(System.Text.Encoding.ASCII.GetBytes($"P4\n{n} {n}\n"))
    for y in 0 .. n-1 do
        let row = Array.zeroCreate<byte> ((n+7)/8)
        let ci = float y * scale - 1.0
        for x in 0 .. n-1 do
            let cr = float x * scale - 1.5
            if inside cr ci cr ci 50 then
                row[x/8] <- row[x/8] ||| (128uy >>> (x%8))
        output.Write(row)
    0
