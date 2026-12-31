import std/[os, strutils]

type Tree = ref object
  digest: uint64
  left, right: Tree

proc mix(x: uint64): uint64 =
  let a = (x xor (x shr 30)) * 0xbf58476d1ce4e5b9'u64
  let b = (a xor (a shr 27)) * 0x94d049bb133111eb'u64
  b xor (b shr 31)

proc combine(left, right: uint64): uint64 =
  mix(left xor ((right shl 17) or (right shr 47)) xor 0xd1b54a32d192ed03'u64)

proc build(depth: int, index: uint64): Tree =
  if depth == 0:
    return Tree(digest: mix(index xor 0x9e3779b97f4a7c15'u64))
  let left = build(depth - 1, index shl 1)
  let right = build(depth - 1, (index shl 1) or 1)
  Tree(left: left, right: right, digest: combine(left.digest, right.digest))

proc verify(tree: Tree): int =
  if tree.left.isNil: return 1
  let l = verify(tree.left)
  let r = verify(tree.right)
  if l == 0 or r == 0 or tree.digest != combine(tree.left.digest, tree.right.digest):
    return 0
  1 + l + r

let depth = if paramCount() > 0: parseInt(paramStr(1)) else: 10
let root = build(depth, 0)
echo root.digest.toHex(16).toLowerAscii, " ", verify(root)
