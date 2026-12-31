type Tree = Leaf of uint64 | Node of uint64 * Tree * Tree
let hash = function Leaf h | Node(h, _, _) -> h

let mix x =
    let a = (x ^^^ (x >>> 30)) * 0xbf58476d1ce4e5b9UL
    let b = (a ^^^ (a >>> 27)) * 0x94d049bb133111ebUL
    b ^^^ (b >>> 31)

let combine left right =
    let r = hash right
    mix (hash left ^^^ ((r <<< 17) ||| (r >>> 47)) ^^^ 0xd1b54a32d192ed03UL)

let rec build d i =
    if d = 0 then Leaf(mix (i ^^^ 0x9e3779b97f4a7c15UL))
    else
        let l = build (d-1) (i <<< 1)
        let r = build (d-1) ((i <<< 1) ||| 1UL)
        Node(combine l r, l, r)

let rec verify = function
    | Leaf _ -> 1L
    | Node(h, l, r) ->
        let lc, rc = verify l, verify r
        if lc > 0L && rc > 0L && h = combine l r then 1L + lc + rc else 0L

[<EntryPoint>]
let main args =
    Benchmark.text <| fun () ->
        let root = build (Benchmark.number 10 args) 0UL
        sprintf "%016x %d\n" (hash root) (verify root)
