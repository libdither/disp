declare const process: {
  argv: string[];
  env: { BENCH_ITERS?: string };
  stdout: { write(data: string | Uint8Array): void };
  stderr: { write(data: string): void };
  hrtime: { bigint(): bigint };
};

const alu = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
  "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
  "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
  "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";

function solve(n: number) {
  const out = new Uint8Array(11*n + 100);
  let pos = 0;
  function section(header: string, length: number, pattern: Uint8Array) {
    for (const c of header) out[pos++] = c.charCodeAt(0);
    let k = 0;
    while (length > 0) {
      const width = Math.min(60, length);
      for (let j = 0; j < width; j++) {
        out[pos++] = pattern[k++];
        if (k === pattern.length) k = 0;
      }
      out[pos++] = 10;
      length -= width;
    }
  }

  // The generator visits all 139968 states once per cycle.
  function random(length: number, bases: string, limits: number[], skip = 0) {
    const table = new Uint8Array(139968);
    limits.forEach((end, i) => table.fill(bases.charCodeAt(i), limits[i-1] || 0, end));
    const pattern = new Uint8Array(Math.min(139968, length));
    let seed = 42;
    for (let i = skip % 139968; i > 0; i--) seed = (3877*seed + 29573) % 139968;
    for (let i = 0; i < pattern.length; i++) {
      seed = (3877*seed + 29573) % 139968;
      pattern[i] = table[seed];
    }
    return pattern;
  }

  section(">ONE Homo sapiens alu\n", 2*n, new TextEncoder().encode(alu));
  section(">TWO IUB ambiguity codes\n", 3*n,
    random(3*n, "acgtBDHKMNRSVWY", [37792, 54588, 71384, 109176, 111975, 114774, 117574, 120373, 123172, 125972, 128771, 131570, 134370, 137169, 139968]));
  section(">THREE Homo sapiens frequency\n", 5*n,
    random(5*n, "acgt", [42404, 70117, 97767, 139968], 3*n));
  return out.subarray(0, pos);
}

const input = Number(process.argv[2]?.trim() || 1000);
const runs = Number(process.env.BENCH_ITERS) || 0;
let output, iteration = 0;
do {
  const start = process.hrtime.bigint();
  output = solve(input);
  if (runs) process.stderr.write(`ITER_NS ${process.hrtime.bigint() - start}\n`);
} while (++iteration < runs);
process.stdout.write(output);
