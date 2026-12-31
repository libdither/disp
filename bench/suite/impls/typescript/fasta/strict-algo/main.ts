import { argument, run } from "./runner.ts";

const alu = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
  "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
  "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
  "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";

function solve(n: number): Uint8Array {
  let seed = 42;
  function random(bases: string, probabilities: number[]) {
    let sum = 0;
    const limits = probabilities.map(p => sum += p);
    return () => {
      seed = (seed * 3877 + 29573) % 139968;
      const x = seed / 139968;
      let j = 0;
      while (x >= limits[j]) j++;
      return bases.charCodeAt(j);
    };
  }

  const output = new Uint8Array(10 * n + Math.ceil(10 * n / 60) + 100);
  let pos = 0;
  function section(header: string, length: number, base: (i: number) => number) {
    for (const c of header) output[pos++] = c.charCodeAt(0);
    for (let i = 0; i < length; i++) {
      output[pos++] = base(i);
      if (i % 60 === 59 || i === length - 1) output[pos++] = 10;
    }
  }

  section(">ONE Homo sapiens alu\n", 2 * n, i => alu.charCodeAt(i % alu.length));
  section(">TWO IUB ambiguity codes\n", 3 * n,
    random("acgtBDHKMNRSVWY", [0.27, 0.12, 0.12, 0.27, ...Array(11).fill(0.02)]));
  section(">THREE Homo sapiens frequency\n", 5 * n,
    random("acgt", [0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008]));
  return output.subarray(0, pos);
}

run(solve, argument(1000));
