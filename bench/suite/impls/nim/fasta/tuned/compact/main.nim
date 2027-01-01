import std/[os, sequtils, strutils]

const alu = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" &
            "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" &
            "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" &
            "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

let n = parseInt((commandLineParams() & "1000")[0])
var seed = 42
proc emit(count: int, bases: string, odds: seq[float] = @[]) =
  for i in 0..<count:
    var j = 0
    if odds.len == 0: j = i mod bases.len
    else:
      seed = (seed * 3877 + 29573) mod 139968
      var r = seed / 139968
      for p in odds:
        if r < p: break
        r -= p
        inc j
    stdout.write bases[j]
    if i mod 60 == 59 or i == count - 1: stdout.write '\n'

echo ">ONE Homo sapiens alu"
emit(2 * n, alu)
echo ">TWO IUB ambiguity codes"
emit(3 * n, "acgtBDHKMNRSVWY", @[0.27, 0.12, 0.12, 0.27] & repeat(0.02, 10))
echo ">THREE Homo sapiens frequency"
emit(5 * n, "acgt", @[0.302954942668, 0.1979883004921, 0.1975473066391])
