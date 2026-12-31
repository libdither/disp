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
  let seed = 42;
  function section(length: number, bases: string, limits?: number[]) {
    let out = "";
    for (let i = 0; i < length; i++) {
      if (limits) {
        seed = (3877*seed + 29573) % 139968;
        out += bases[limits.findIndex(x => seed < x)];
      } else out += bases[i % bases.length];
      if (i%60 === 59 || i+1 === length) out += "\n";
    }
    return out;
  }
  return ">ONE Homo sapiens alu\n" + section(2*n, alu)
    + ">TWO IUB ambiguity codes\n" + section(3*n, "acgtBDHKMNRSVWY",
      [37792, 54588, 71384, 109176, 111975, 114774, 117574, 120373, 123172, 125972, 128771, 131570, 134370, 137169, 139968])
    + ">THREE Homo sapiens frequency\n" + section(5*n, "acgt", [42404, 70117, 97767, 139968]);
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
