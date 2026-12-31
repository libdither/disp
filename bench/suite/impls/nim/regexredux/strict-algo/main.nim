import std/strutils

const variants = [
  "agggtaaa|tttaccct",
  "[cgt]gggtaaa|tttaccc[acg]",
  "a[act]ggtaaa|tttacc[agt]t",
  "ag[act]gtaaa|tttac[agt]ct",
  "agg[act]taaa|ttta[agt]cct",
  "aggg[acg]aaa|ttt[cgt]ccct",
  "agggt[cgt]aa|tt[acg]accct",
  "agggta[cgt]a|t[acg]taccct",
  "agggtaa[cgt]|[acg]ttaccct",
]

proc countVariants(sequence: string) =
  var codes: array[char, int]
  for c in char.low .. char.high: codes[c] = -1
  for i, c in "acgt":
    codes[c] = i
    codes[c.toUpperAscii] = i
  var lookup: array[65536, int8]
  for entry in lookup.mitems: entry = -1
  for direction, pattern in ["agggtaaa", "tttaccct"]:
    var key = 0
    for c in pattern: key = (key shl 2) or codes[c]
    lookup[key] = 0
    for i in 0 ..< 8:
      let id = if direction == 0: i + 1 else: 8 - i
      for change in 1 .. 3:
        lookup[key xor (change shl (2 * (7 - i)))] = int8(id)

  var counts, available: array[9, int]
  var window, valid: int
  for i, c in sequence:
    if codes[c] < 0:
      valid = 0
      continue
    window = ((window shl 2) or codes[c]) and 0xffff
    inc valid
    let id = lookup[window]
    if valid >= 8 and id >= 0 and i - 7 >= available[id]:
      inc counts[id]
      available[id] = i + 1
  for i, pattern in variants:
    echo pattern, " ", counts[i]

proc substitute(src: string, dst: var string, patterns: openArray[string], replacement: string) =
  dst.setLen(0)
  var i = 0
  while i < src.len:
    var matched = false
    for pattern in patterns:
      if src.continuesWith(pattern, i):
        dst.add(replacement)
        i += pattern.len
        matched = true
        break
    if not matched:
      dst.add(src[i])
      inc i

proc collapse(src: string, dst: var string, opening, closing, replacement: char, minSize: int) =
  dst.setLen(0)
  var i = 0
  while i < src.len:
    if src[i] == opening:
      let stop = src.find(closing, i + 1)
      if stop == -1:
        dst.add(src[i .. ^1])
        break
      if stop - i - 1 >= minSize:
        dst.add(replacement)
        i = stop + 1
        continue
    dst.add(src[i])
    inc i

let raw = stdin.readAll()
var a = newStringOfCap(raw.len)
var i = 0
while i < raw.len:
  if raw[i] == '>':
    let stop = raw.find('\n', i)
    if stop >= 0:
      i = stop + 1
      continue
  if raw[i] != '\n': a.add(raw[i])
  inc i
let length = a.len
countVariants(a)
var b = newStringOfCap(length)
substitute(a, b, ["tHaN", "tHat"], "<4>")
substitute(b, a, ["aND", "caN", "HaD", "HaS", "WaS"], "<3>")
substitute(a, b, ["aN", "aS", "at", "BY"], "<2>")
collapse(b, a, '<', '>', '|', 0)
collapse(a, b, '|', '|', '-', 1)
echo "\n", raw.len, "\n", length, "\n", b.len
