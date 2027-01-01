#!/usr/bin/env python
from stress import emit, word_lit


def shared(edited):
    c = 0xBF58476D1CE4E5B9 if edited else 0x9E3779B97F4A7C15
    return f"""datatype node = Node Word64.word Word64.word;
fun combine (Node x y) k =
  let val a = plus (plus (xor x (right y 11)) k) (word {c})
      val b = plus (xor y (left a 5)) (triple k)
  in Node (mix a 17) (mix b 19) end;
fun checksum acc (Node a b) i =
  xor (Word64.ror acc (word 61)) (xor a (plus (left b 1) (word i)));
val acc = word 0;
val prev = seed;
"""


def block(i, extra, mask):
    arg = f"(Rec_{i-1} x)" if i else "s"
    node = "x" if i else "(Node s (xor s (word 0x5555555555555555)))"
    return f"""datatype rec_{i} = Rec_{i} node;
fun lift_{i} {arg} = Rec_{i} (combine {node} ({word_lit(17*i + 3 + extra, mask)}));
val prev = lift_{i} prev;
val Rec_{i} value = prev;
val acc = checksum acc value {i};
"""


if __name__ == "__main__":
    emit(shared, block, "val bad = lift_0 prev;")
