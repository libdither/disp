import std/[algorithm, strutils]

var bases = ""
proc flush() =
  bases.reverse()
  for i in countup(0, bases.high, 60):
    echo bases[i..<min(i + 60, bases.len)]
  bases.setLen(0)

for line in stdin.readAll.splitLines(keepEol = true):
  if line.startsWith('>'):
    flush()
    stdout.write line
  else:
    for c in line:
      if c in {'\r', '\n'}: break
      let i = "ABCDGHKMNRSTUVWY".find(c.toUpperAscii)
      bases.add(if i < 0: c else: "TVGHCDMKNYSAABWR"[i])
flush()
