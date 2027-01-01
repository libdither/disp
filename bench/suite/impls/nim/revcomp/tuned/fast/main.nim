import std/strutils

var complement: array[char, char]
for c in char.low..char.high: complement[c] = c
for i, c in "ABCDGHKMNRSTUVWY":
  complement[c] = "TVGHCDMKNYSAABWR"[i]
  complement[c.toLowerAscii] = complement[c]

proc writeSequence(input: string, start, stop: int) =
  var buffer: array[61 * 1024, char]
  var used = 0
  for i in countdown(stop - 1, start):
    let c = input[i]
    if c in {'\r', '\n'}: continue
    buffer[used] = complement[c]
    inc used
    if used mod 61 == 60:
      buffer[used] = '\n'
      inc used
      if used == buffer.len:
        if stdout.writeBuffer(addr buffer[0], used) != used: raise newException(IOError, "write")
        used = 0
  if used mod 61 != 0:
    buffer[used] = '\n'
    inc used
  if stdout.writeBuffer(addr buffer[0], used) != used: raise newException(IOError, "write")

let input = stdin.readAll()
var start, i: int
while i < input.len:
  if input[i] == '>' and (i == 0 or input[i - 1] in {'\r', '\n'}):
    writeSequence(input, start, i)
    let header = i
    while i < input.len and input[i] notin {'\r', '\n'}: inc i
    if i < input.len and input[i] == '\r': inc i
    if i < input.len and input[i] == '\n': inc i
    stdout.write input[header..<i]
    start = i
  else:
    inc i
writeSequence(input, start, input.len)
