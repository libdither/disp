@[inline] def mix64 (x0 : UInt64) : UInt64 :=
  let x := (x0 ^^^ (x0 >>> 30)) * 0xBF58476D1CE4E5B9
  let x := (x ^^^ (x >>> 27)) * 0x94D049BB133111EB
  x ^^^ (x >>> 31)

@[inline] def nodeHash (lh rh : UInt64) : UInt64 :=
  let rot := (rh <<< 17) ||| (rh >>> 47)
  mix64 (lh ^^^ rot ^^^ 0xD1B54A32D192ED03)

inductive MNode where
  | leaf (h : UInt64)
  | branch (h : UInt64) (l r : MNode)

@[inline] def MNode.hash : MNode → UInt64
  | .leaf h => h
  | .branch h _ _ => h

def buildTree : Nat → UInt64 → MNode
  | 0, idx => .leaf (mix64 (idx ^^^ 0x9E3779B97F4A7C15))
  | d + 1, idx =>
    let l := buildTree d (idx <<< 1)
    let r := buildTree d ((idx <<< 1) ||| 1)
    .branch (nodeHash l.hash r.hash) l r

def verifyTree : MNode → UInt64
  | .leaf _ => 1
  | .branch h l r =>
    if h == nodeHash l.hash r.hash then
      let lc := verifyTree l
      if lc == 0 then 0
      else
        let rc := verifyTree r
        if rc == 0 then 0 else 1 + lc + rc
    else 0

def toHex16 (v : UInt64) : String := Id.run do
  let digits := "0123456789abcdef".toUTF8
  let mut out := ByteArray.emptyWithCapacity 16
  for i in [0:16] do
    let shift : UInt64 := (60 - i * 4).toUInt64
    let nib := ((v >>> shift) &&& 0xF).toNat
    out := out.push (digits.get! nib)
  return String.fromUTF8! out

def main (args : List String) : IO Unit := do
  let d : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 10
  let root := buildTree d 0
  let verified := verifyTree root
  IO.println s!"{toHex16 root.hash} {verified}"
