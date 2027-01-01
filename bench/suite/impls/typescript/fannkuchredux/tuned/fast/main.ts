declare const process: {
  argv: string[];
  env: { BENCH_ITERS?: string };
  stdout: { write(data: string | Uint8Array): void };
  stderr: { write(data: string): void };
  hrtime: { bigint(): bigint };
};

function solve(n: number) {
  const p = Int32Array.from({ length: n }, (_, i) => i);
  const count = p.slice(), q = new Int32Array(n);
  let sum = 0, best = 0, sign = 1;
  while (n > 1) {
    let k = p[0];
    if (k) {
      let flips = 1;
      if (p[k]) {
        for (let i = 1; i < n; i++) q[i] = p[i];
        while (q[k]) {
          // Keep the head in k and reverse only the interior of each prefix.
          for (let i = 1, j = k-1; i < j; i++, j--) {
            const tmp = q[i];
            q[i] = q[j];
            q[j] = tmp;
          }
          const next = q[k];
          q[k] = k;
          k = next;
          flips++;
        }
      }
      if (flips > best) best = flips;
      sum += sign * flips;
    }
    const a = p[0];
    p[0] = p[1];
    p[1] = a;
    sign = -sign;
    if (sign < 0) continue;
    let r = 2;
    for (; r < n; r++) {
      const first = p[0];
      for (let i = 0; i < r; i++) p[i] = p[i+1];
      p[r] = first;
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
