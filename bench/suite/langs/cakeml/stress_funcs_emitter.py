#!/usr/bin/env python
from stress import emit, word_lit


def shared(edited):
    c = 0xBF58476D1CE4E5B9 if edited else 0x9E3779B97F4A7C15
    return f"""fun sharedMix x k =
  let val a = plus (plus (mix x 13) k) (word {c})
      val b = plus (xor a (left a 7)) (triple k)
  in mix b 17 end;
val acc = seed;
"""


def block(i, extra, mask):
    return f"""fun fn_{i} x =
  let val v0 = sharedMix x ({word_lit(17*i + 3 + extra, mask)})
      val v1 = plus (mix v0 11) (word {31*i + 7})
      val v2 = if Word64.andb v1 (word 1) = word 0
               then xor (plus v1 (word {13*i + 5})) (left v1 5)
               else plus (xor v1 (word {29*i + 11})) (right v1 3)
  in mix v2 19 end;
val acc = xor (fn_{i} acc) (plus (left acc 1) (word {i}));
"""


if __name__ == "__main__":
    emit(shared, block, "val bad = fn_0 True;")
