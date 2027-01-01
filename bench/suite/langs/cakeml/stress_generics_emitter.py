#!/usr/bin/env python
from stress import emit, word_lit


def shared(edited):
    c = 0x2545F4914F6CDD1D if edited else 0x94D049BB133111EB
    return f"""fun step salt tag acc =
  let val s = salt tag
      val a = plus (plus (mix acc 13) s) (word {c})
      val b = word (int (xor a (left a 7)) * int (Word64.orb s (word 1)))
  in mix b 17 end;
val acc = seed;
"""


def block(i, extra, mask):
    salt = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + extra) % (1 << 64)
    return f"""datatype tag_{i} = Tag_{i};
fun salt_{i} Tag_{i} = {word_lit(salt, mask)};
val acc = xor (step salt_{i} Tag_{i} acc) (plus (left acc 1) (word {i}));
"""


if __name__ == "__main__":
    emit(shared, block, "val bad = step salt_0 True acc;")
