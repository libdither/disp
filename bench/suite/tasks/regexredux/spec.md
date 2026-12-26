# Task: `regexredux` (CLBG DNA Pattern Count & Substitution)

## CLI & Output
- Stdin: FASTA output from `fasta`. No CLI arguments.
- Stdout:
  1. 9 lines `<pattern> <count>\n` for the 9 standard CLBG case-insensitive DNA patterns.
  2. Blank line.
  3. Three integer lines: initial stdin byte length `ilen`, header/newline-stripped length `clen`, and final length `flen` after applying the 5 sequential CLBG substitutions (`tHa[Nt]`->`<4>`, `aND|caN|Ha[DS]|WaS`->`<3>`, `a[NSt]|BY`->`<2>`, `<[^>]*>`->`|`, `\|[^|][^|]*\|`->`-`).

## Algorithm (`strict-algo`)
- Zero external regex C libraries (no PCRE2/Oniguruma/libc regex FFI in `strict-algo`).
- Strip `>...\n` header lines and `\n` bytes into a flat buffer, recording `ilen` and `clen`.
- Count all 9 8-base DNA variants in a single linear pass using a rolling 3-bit-per-base window (matching `bench/clbg/regexredux.disp`) or equivalent deterministic finite matcher (non-overlapping matches for identical consecutive 8-mers — note standard `re.findall` on these 8-base patterns matches identical counts with single-pass rolling check since `agggtaaa` / `tttaccct` and 1-base mutations never self-overlap within 8 chars!).
- Apply the 5 deterministic linear-time substitution passes across ping-pong byte buffers (producing exact `flen`).
- Single-threaded.
