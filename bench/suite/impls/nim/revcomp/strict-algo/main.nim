import std/[algorithm, strutils]

proc flush(sequence: var string) =
  sequence.reverse()
  for start in countup(0, sequence.len - 1, 60):
    stdout.writeLine(sequence[start ..< min(start + 60, sequence.len)])
  sequence.setLen(0)

var complement: array[char, char]
for c in char.low .. char.high: complement[c] = c
for i, c in "ABCDGHKMNRSTUVWY":
  complement[c] = "TVGHCDMKNYSAABWR"[i]
  complement[c.toLowerAscii] = complement[c]

let input = stdin.readAll()
var sequence = ""
var i = 0
while i < input.len:
  let start = i
  while i < input.len and input[i] notin {'\r', '\n'}: inc i
  let stop = i
  if i < input.len and input[i] == '\r': inc i
  if i < input.len and input[i] == '\n': inc i
  if input[start] == '>':
    flush(sequence)
    stdout.write(input[start ..< i])
  else:
    for j in start ..< stop:
      sequence.add(complement[input[j]])
flush(sequence)
