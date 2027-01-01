# Suffix array and longest common prefixes

For positive N, generate N DNA symbols from state 42. Update state by
(1664525 × state + 1013904223) modulo 2^32, then use its high two bits as the
next symbol in A,C,G,T order. No stdin.

Sort the zero-based suffix positions by prefix doubling with two stable counting
passes per round and a sentinel smaller than every symbol. Compute each suffix's
LCP with its predecessor using Kasai's algorithm (first LCP zero). In a separate
linear pass check inverse ranks, lexicographic order by first symbol and tail rank,
both LCP bounds and the mismatch or suffix end at the claimed boundary.

Starting at zero, hash the sorted positions i by (257 × hash + i + 1) modulo
1000000007. Print hash, LCP sum and maximum LCP separated by spaces and a newline.
