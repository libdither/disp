import std/[algorithm, strutils, tables]

const bases = "ACGT"

proc frequencies(counts: openArray[int], total: int) =
  var rows: seq[tuple[negative: int, key: string]]
  for i, count in counts:
    let key = if counts.len == 4: $bases[i] else: $bases[i div 4] & bases[i mod 4]
    rows.add((-count, key))
  rows.sort()
  for (negative, key) in rows:
    let pct = (total - 200000 * negative) div (2 * total)
    echo key, " ", pct div 1000, ".", align($(pct mod 1000), 3, '0')
  echo ""

var dna: seq[byte]
var collecting = false
for line in stdin.lines:
  if line.startsWith(">"):
    if collecting: break
    collecting = line.startsWith(">THREE")
  elif collecting:
    for c in line.strip:
      dna.add(byte(bases.find(c.toUpperAscii)))

var single: array[4, int]
var pairs: array[16, int]
for i, base in dna:
  inc single[base]
  if i > 0: inc pairs[4 * dna[i - 1] + base]
frequencies(single, max(1, dna.len))
frequencies(pairs, max(1, dna.len - 1))

for query in ["GGT", "GGTA", "GGTATT", "GGTATTTTAATT", "GGTATTTTAATTTATAGT"]:
  let mask = (1'u64 shl (2 * query.len)) - 1
  var counts = initCountTable[uint64]()
  var key, target: uint64
  for i, base in dna:
    key = ((key shl 2) or uint64(base)) and mask
    if i >= query.len - 1: counts.inc(key)
  for c in query:
    target = (target shl 2) or uint64(bases.find(c))
  echo counts[target], "\t", query
