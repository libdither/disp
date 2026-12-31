import std/[os, strutils]

const alu =
  "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" &
  "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" &
  "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" &
  "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

proc randomSequence(count: int, seed: var int, alphabet: string, probabilities: openArray[float]) =
  var thresholds: seq[float]
  var total = 0.0
  for p in probabilities:
    total += p
    thresholds.add(total)
  for start in countup(0, count - 1, 60):
    var line = newString(min(60, count - start))
    for c in line.mitems:
      seed = (seed * 3877 + 29573) mod 139968
      let r = float(seed) / 139968.0
      var i = 0
      while r >= thresholds[i]: inc i
      c = alphabet[i]
    stdout.writeLine(line)

let n = if paramCount() > 0: parseInt(paramStr(1)) else: 1000
var seed = 42
stdout.writeLine(">ONE Homo sapiens alu")
for start in countup(0, 2 * n - 1, 60):
  var line = newString(min(60, 2 * n - start))
  for i in 0 ..< line.len:
    line[i] = alu[(start + i) mod alu.len]
  stdout.writeLine(line)
stdout.writeLine(">TWO IUB ambiguity codes")
randomSequence(3 * n, seed, "acgtBDHKMNRSVWY",
  [0.27, 0.12, 0.12, 0.27, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02])
stdout.writeLine(">THREE Homo sapiens frequency")
randomSequence(5 * n, seed, "acgt", [0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008])
