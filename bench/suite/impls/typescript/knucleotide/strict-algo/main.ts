import { run, stdin } from "./runner.ts";

const bases = "ACGT";
const codes = new Uint8Array(256).fill(4);
for (let i = 0; i < 4; i++) {
  codes[bases.charCodeAt(i)] = codes[bases.charCodeAt(i) + 32] = i;
}

function extract(input: Uint8Array): Uint8Array {
  const header = new TextEncoder().encode(">THREE");
  const seq = new Uint8Array(input.length);
  let size = 0, collecting = false;
  for (let i = 0; i < input.length;) {
    const start = i;
    while (i < input.length && input[i] !== 10 && input[i] !== 13) i++;
    if (input[start] === 62) {
      if (collecting) break;
      collecting = header.every((c, j) => input[start + j] === c);
    } else if (collecting) {
      let lo = start, hi = i;
      while (lo < hi && input[lo] <= 32) lo++;
      while (lo < hi && input[hi - 1] <= 32) hi--;
      for (let j = lo; j < hi; j++) seq[size++] = codes[input[j]];
    }
    i++;
  }
  return seq.subarray(0, size);
}

function frequency(counts: Float64Array, total: number): string {
  const t = BigInt(Math.max(1, total));
  const keys = Array.from(counts.keys()).sort((a, b) => counts[b] - counts[a] || a - b);
  let result = "";
  for (const k of keys) {
    const label = counts.length === 4 ? bases[k] : bases[k >> 2] + bases[k & 3];
    const pct = (200000n * BigInt(counts[k]) + t) / (2n * t);
    result += `${label} ${pct / 1000n}.${String(pct % 1000n).padStart(3, "0")}\n`;
  }
  return result + "\n";
}

function count(seq: Uint8Array, query: string): number {
  const counts = new Map<number, number>();
  // Up to 36 bits. Multiplication and remainder preserve the high bits.
  const modulus = 4 ** query.length;
  let key = 0, valid = 0;
  for (const c of seq) {
    if (c === 4) {
      key = valid = 0;
      continue;
    }
    key = (key * 4 + c) % modulus;
    if (++valid >= query.length) counts.set(key, (counts.get(key) ?? 0) + 1);
  }
  let target = 0;
  for (const c of query) target = target * 4 + bases.indexOf(c);
  return counts.get(target) ?? 0;
}

function solve(input: Uint8Array): string {
  const seq = extract(input);
  const singles = new Float64Array(4), pairs = new Float64Array(16);
  for (let i = 0; i < seq.length; i++) {
    if (seq[i] === 4) continue;
    singles[seq[i]]++;
    if (i && seq[i - 1] !== 4) pairs[4 * seq[i - 1] + seq[i]]++;
  }
  let out = frequency(singles, seq.length) + frequency(pairs, seq.length - 1);
  for (const q of ["GGT", "GGTA", "GGTATT", "GGTATTTTAATT", "GGTATTTTAATTTATAGT"]) {
    out += `${count(seq, q)}\t${q}\n`;
  }
  return out;
}

run(solve, stdin());
