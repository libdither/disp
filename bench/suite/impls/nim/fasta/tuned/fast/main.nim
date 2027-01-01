import std/[os, sequtils, strutils]

const alu = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" &
            "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" &
            "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" &
            "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

proc generate(count: int, seed: var int, bases: string, odds: openArray[float]) =
  var table: array[139968, char]
  var total = 0.0
  var index = 0
  for i, p in odds:
    total += p
    while index < table.len and index / table.len < total:
      table[index] = bases[i]
      inc index
  var buffer: array[61 * 1024, char]
  var remaining = count
  while remaining > 0:
    var used = 0
    while used < buffer.len and remaining > 0:
      let width = min(60, remaining)
      for _ in 1..width:
        seed = (seed * 3877 + 29573) mod table.len
        buffer[used] = table[seed]
        inc used
      buffer[used] = '\n'
      inc used
      remaining -= width
    if stdout.writeBuffer(addr buffer[0], used) != used: raise newException(IOError, "write")

let n = if paramCount() > 0: parseInt(paramStr(1)) else: 1000
var seed = 42
echo ">ONE Homo sapiens alu"
const repeated = alu & alu
for start in countup(0, 2 * n - 1, 60):
  let pos = start mod alu.len
  stdout.writeLine repeated[pos..<pos + min(60, 2 * n - start)]
echo ">TWO IUB ambiguity codes"
generate(3 * n, seed, "acgtBDHKMNRSVWY", @[0.27, 0.12, 0.12, 0.27] & repeat(0.02, 11))
echo ">THREE Homo sapiens frequency"
generate(5 * n, seed, "acgt", [0.302954942668, 0.1979883004921, 0.1975473066391, 0.3015094502008])
