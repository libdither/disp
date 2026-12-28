def toHex16 (v : UInt64) : String := Id.run do
  let digits := "0123456789abcdef".toUTF8
  let mut out := ByteArray.emptyWithCapacity 16
  for i in [0:16] do
    let shift : UInt64 := (60 - i * 4).toUInt64
    let nib := ((v >>> shift) &&& 0xF).toNat
    out := out.push (digits.get! nib)
  return String.fromUTF8! out

def runLru (n : Nat) : UInt64 × UInt64 × UInt64 × UInt32 × UInt64 := Id.run do
  let noneIdx : UInt32 := 256
  let cap : UInt32 := 256
  let fnvPrime : UInt64 := 1099511628211
  let mut pos : Array UInt32 := Array.replicate 512 noneIdx
  let mut nodeKey : Array UInt32 := Array.replicate 256 0
  let mut nodeVal : Array UInt32 := Array.replicate 256 0
  let mut nodePrev : Array UInt32 := Array.replicate 256 noneIdx
  let mut nodeNext : Array UInt32 := Array.replicate 256 noneIdx
  let mut head : UInt32 := noneIdx
  let mut tail : UInt32 := noneIdx
  let mut size : UInt32 := 0
  let mut state : UInt64 := 0x123456789ABCDEF0
  let mut checksum : UInt64 := 0xCBF29CE484222325
  let mut hits : UInt64 := 0
  let mut misses : UInt64 := 0
  let mut evictions : UInt64 := 0
  for step in [0:n] do
    state := state * 6364136223846793005 + 1442695040888963407
    let op : UInt64 := (state >>> 32) % 10
    let key64 : UInt64 := (state >>> 16) &&& 511
    let keyNat : Nat := key64.toNat
    if op < 6 then
      let idx := pos[keyNat]!
      if idx != noneIdx then
        let idxNat := idx.toNat
        if idx != head then
          let p := nodePrev[idxNat]!
          let nx := nodeNext[idxNat]!
          if p != noneIdx then
            nodeNext := nodeNext.set! p.toNat nx
          else
            head := nx
          if nx != noneIdx then
            nodePrev := nodePrev.set! nx.toNat p
          else
            tail := p
          nodePrev := nodePrev.set! idxNat noneIdx
          nodeNext := nodeNext.set! idxNat head
          if head != noneIdx then
            nodePrev := nodePrev.set! head.toNat idx
          else
            tail := idx
          head := idx
        hits := hits + 1
        let v := (nodeVal[idxNat]!).toUInt64
        checksum := (checksum ^^^ v) * fnvPrime
      else
        misses := misses + 1
        checksum := (checksum ^^^ (key64 + 1)) * fnvPrime
    else
      let val : UInt32 := (((state >>> 8) ^^^ step.toUInt64) &&& 0xFFFFFFFF).toUInt32
      let idx := pos[keyNat]!
      if idx != noneIdx then
        let idxNat := idx.toNat
        nodeVal := nodeVal.set! idxNat val
        if idx != head then
          let p := nodePrev[idxNat]!
          let nx := nodeNext[idxNat]!
          if p != noneIdx then
            nodeNext := nodeNext.set! p.toNat nx
          else
            head := nx
          if nx != noneIdx then
            nodePrev := nodePrev.set! nx.toNat p
          else
            tail := p
          nodePrev := nodePrev.set! idxNat noneIdx
          nodeNext := nodeNext.set! idxNat head
          if head != noneIdx then
            nodePrev := nodePrev.set! head.toNat idx
          else
            tail := idx
          head := idx
      else
        if size == cap then
          let ev := tail
          let evNat := ev.toNat
          evictions := evictions + 1
          let oldKey := nodeKey[evNat]!
          pos := pos.set! oldKey.toNat noneIdx
          nodeKey := nodeKey.set! evNat key64.toUInt32
          nodeVal := nodeVal.set! evNat val
          pos := pos.set! keyNat ev
          let p := nodePrev[evNat]!
          nodeNext := nodeNext.set! p.toNat noneIdx
          tail := p
          nodePrev := nodePrev.set! evNat noneIdx
          nodeNext := nodeNext.set! evNat head
          nodePrev := nodePrev.set! head.toNat ev
          head := ev
        else
          let ni := size
          let niNat := ni.toNat
          size := size + 1
          nodeKey := nodeKey.set! niNat key64.toUInt32
          nodeVal := nodeVal.set! niNat val
          pos := pos.set! keyNat ni
          nodePrev := nodePrev.set! niNat noneIdx
          nodeNext := nodeNext.set! niNat head
          if head != noneIdx then
            nodePrev := nodePrev.set! head.toNat ni
          else
            tail := ni
          head := ni
  let mut cur := head
  while cur != noneIdx do
    let cNat := cur.toNat
    let k := (nodeKey[cNat]!).toUInt64
    let v := (nodeVal[cNat]!).toUInt64
    checksum := (checksum ^^^ ((k <<< 32) ||| v)) * fnvPrime
    cur := nodeNext[cNat]!
  return (hits, misses, evictions, size, checksum)

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 2000
  let (hits, misses, evictions, size, checksum) := runLru n
  IO.println s!"{hits} {misses} {evictions} {size} {toHex16 checksum}"
