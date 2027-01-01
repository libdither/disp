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

let distance2 (a: float[]) (b: float[]) =
    let x, y, z = a[0]-b[0], a[1]-b[1], a[2]-b[2]
    x*x + y*y + z*z

let energy (system: float[][]) =
    let mutable e = 0.0
    for i in 0 .. 4 do
        let a = system[i]
        e <- e + 0.5 * a[6] * (a[3]*a[3] + a[4]*a[4] + a[5]*a[5])
        for j in i+1 .. 4 do
            let b = system[j]
            e <- e - a[6] * b[6] / sqrt (distance2 a b)
    e

[<EntryPoint>]
let main args =
    Benchmark.text <| fun () ->
        let system = bodies ()
        for k in 3 .. 5 do
            let momentum = system |> Array.sumBy (fun b -> b[k] * b[6])
            system[0][k] <- -momentum / mass
        let before = energy system
        for _ in 1 .. Benchmark.number 1000 args do
            for i in 0 .. 4 do
                let a = system[i]
                for j in i+1 .. 4 do
                    let b = system[j]
                    let x = a[0] - b[0]
                    let y = a[1] - b[1]
                    let z = a[2] - b[2]
                    let d = x*x + y*y + z*z
                    let mag = 0.01 / (d * sqrt d)
                    a[3] <- a[3] - x*b[6]*mag
                    a[4] <- a[4] - y*b[6]*mag
                    a[5] <- a[5] - z*b[6]*mag
                    b[3] <- b[3] + x*a[6]*mag
                    b[4] <- b[4] + y*a[6]*mag
                    b[5] <- b[5] + z*a[6]*mag
                a[0] <- a[0] + 0.01*a[3]
                a[1] <- a[1] + 0.01*a[4]
                a[2] <- a[2] + 0.01*a[5]
        sprintf "%.9f\n%.9f\n" before (energy system)
