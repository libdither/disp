# Task: `knucleotide` (CLBG k-nucleotide Frequency Table)

## CLI & Output
- Stdin: FASTA output from `fasta` containing a `>THREE` DNA sequence section. No CLI arguments.
- Stdout:
  1. All 4 1-mer (`A, C, G, T`) frequencies sorted by count descending then lexicographically ascending, formatted `<KEY> <PCT>\n` with half-up 3-decimal percentage `(200000 * count + total) // (2 * total)` scaled by `1/1000`.
  2. Blank line.
  3. All 16 2-mer frequencies sorted by count descending then key ascending, same format (denominator `max(1, len(seq) - 1)`).
  4. Blank line.
  5. Exact counts formatted `<COUNT>\t<PATTERN>\n` for `GGT`, `GGTA`, `GGTATT`, `GGTATTTTAATT`, `GGTATTTTAATTTATAGT`.

## Algorithm (`strict-algo`)
- Encode `A=0, C=1, G=2, T=3` (case-insensitive, ignoring newlines) from the `>THREE` section into a flat byte array.
- Count 1-mers and 2-mers in direct arrays of size 4 and 16.
- For `k in (3, 4, 6, 12, 18)`, count all rolling 2-bit packed `u64` k-mers in an open-addressed hash table (or language stdlib hash map), then look up the target pattern.
- Single-threaded, no external libraries.
