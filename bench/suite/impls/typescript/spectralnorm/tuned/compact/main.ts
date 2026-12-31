declare const process: {
  argv: string[];
  env: { BENCH_ITERS?: string };
  stdout: { write(data: string | Uint8Array): void };
  stderr: { write(data: string): void };
  hrtime: { bigint(): bigint };
};

function solve(n: number) {
  function multiply(u: Float64Array, out: Float64Array, transpose: boolean) {
    for (let i = 0; i < n; i++) {
      let sum = 0;
      for (let j = 0; j < n; j++) {
        const k = i+j;
        sum += (1/(k*(k+1)/2 + (transpose ? j : i) + 1))*u[j];
      }
      out[i] = sum;
    }
  }
  const u = new Float64Array(n).fill(1), v = new Float64Array(n), tmp = new Float64Array(n);
  for (let k = 0; k < 10; k++) {
    multiply(u, tmp, false);
    multiply(tmp, v, true);
    multiply(v, tmp, false);
    multiply(tmp, u, true);
  }
  let uv = 0, vv = 0;
  for (let i = 0; i < n; i++) {
    uv += u[i]*v[i];
    vv += v[i]*v[i];
  }
  return Math.sqrt(uv/vv).toFixed(9) + "\n";
}

const input = Number(process.argv[2]?.trim() || 100);
const runs = Number(process.env.BENCH_ITERS) || 0;
let output, iteration = 0;
do {
  const start = process.hrtime.bigint();
  output = solve(input);
  if (runs) process.stderr.write(`ITER_NS ${process.hrtime.bigint() - start}\n`);
} while (++iteration < runs);
process.stdout.write(output);
