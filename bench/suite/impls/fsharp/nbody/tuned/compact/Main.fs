let mass = 4.0 * System.Math.PI * System.Math.PI
let year = 365.24

let bodies () =
    [|
        [|0.0; 0.0; 0.0;
            0.0; 0.0; 0.0; mass|]
        [|4.841431442464721; -1.1603200440274284; -0.10362204447112311;
            0.001660076642744037 * year; 0.007699011184197404 * year; -6.90460016972063e-05 * year; 0.0009547919384243266 * mass|]
        [|8.34336671824458; 4.124798564124305; -0.4035234171143214;
            -0.002767425107268624 * year; 0.004998528012349172 * year; 2.3041729757376393e-05 * year; 0.0002858859806661308 * mass|]
        [|12.894369562139131; -15.111151401698631; -0.22330757889265573;
            0.002964601375647616 * year; 0.0023784717395948095 * year; -2.9658956854023756e-05 * year; 4.366244043351563e-05 * mass|]
        [|15.379697114850917; -25.919314609987964; 0.17925877295037118;
            0.0026806777249038932 * year; 0.001628241700382423 * year; -9.515922545197159e-05 * year; 5.1513890204661145e-05 * mass|]
    |]


[<EntryPoint>]
let main args =
    let planets = bodies ()
    for k in 3 .. 5 do
        let momentum = planets |> Array.sumBy (fun a -> a[k]*a[6])
        planets[0][k] <- -momentum / mass
    let step advance =
        let mutable e = 0.0
        for i in 0 .. 4 do
            let a = planets[i]
            if not advance then e <- e + a[6]/2.0 * (a[3]*a[3] + a[4]*a[4] + a[5]*a[5])
            for j in i+1 .. 4 do
                let b = planets[j]
                let delta = Array.init 3 (fun k -> a[k]-b[k])
                let d = delta |> Array.sumBy (fun x -> x*x)
                if advance then
                    let mag = 0.01 / (d * sqrt d)
                    for k in 0 .. 2 do
                        a[k+3] <- a[k+3] - delta[k]*b[6]*mag
                        b[k+3] <- b[k+3] + delta[k]*a[6]*mag
                else e <- e - a[6]*b[6] / sqrt d
            if advance then
                for k in 0 .. 2 do a[k] <- a[k] + 0.01*a[k+3]
        e
    printfn "%.9f" (step false)
    let n = if args.Length = 0 then 1000 else int args[0]
    for _ in 1 .. n do step true |> ignore
    printfn "%.9f" (step false)
    0
