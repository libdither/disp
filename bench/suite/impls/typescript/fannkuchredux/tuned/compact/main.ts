declare const process: {
  argv: string[];
  env: { BENCH_ITERS?: string };
  stdout: { write(data: string | Uint8Array): void };
  stderr: { write(data: string): void };
  hrtime: { bigint(): bigint };
};

function solve(n: number) {
  const p = Array.from({ length: n }, (_, i) => i);
  const count = p.slice();
  let sum = 0, best = 0, sign = 1;
  while (n > 1) {
    const q = p.slice();
    let flips = 0;
    while (q[0]) {
      const k = q[0] + 1;
      q.unshift(...q.splice(0, k).reverse());
      flips++;
    }
    best = Math.max(best, flips);
    sum += sign * flips;
    sign = -sign;
    let r = 1;
    for (; r < n; r++) {
      p.splice(r, 0, p.shift()!);
      if (count[r]--) break;
      count[r] = r;
    }
    if (r === n) break;
  }
  return `${sum}\nPfannkuchen(${n}) = ${best}\n`;
}

const input = Number(process.argv[2]?.trim() || 7);
const runs = Number(process.env.BENCH_ITERS) || 0;
let output, iteration = 0;
do {
  const start = process.hrtime.bigint();
  output = solve(input);
  if (runs) process.stderr.write(`ITER_NS ${process.hrtime.bigint() - start}\n`);
} while (++iteration < runs);
process.stdout.write(output);
