declare const process: {
  argv: string[];
  env: { BENCH_ITERS?: string };
  stdout: { write(data: string | Uint8Array): void };
  stderr: { write(data: string): void };
  hrtime: { bigint(): bigint };
};

function solve(n: number) {
  const header = new TextEncoder().encode(`P4\n${n} ${n}\n`);
  const stride = Math.ceil(n/8), scale = 2/n;
  const out = new Uint8Array(header.length + n*stride);
  out.set(header);
  const real = Float64Array.from({ length: n }, (_, x) => x*scale - 1.5);
  for (let y = 0; y < n; y++) {
    const b = y*scale - 1;
    const row = header.length + y*stride;
    for (let x = 0; x < n; x++) {
      const a = real[x], u = a-0.25, q = u*u + b*b;
      const inside = q*(q+u) < 0.25*b*b || (a+1)*(a+1) + b*b < 0.0625;
      let r = a, z = b, k = inside ? 50 : 0;
      for (; k < 50; k++) {
        const rr = r*r, zz = z*z;
        if (rr + zz > 4) break;
        z = (r+r)*z + b;
        r = rr - zz + a;
      }
      if (k === 50) out[row + (x >> 3)] |= 128 >> (x & 7);
    }
  }
  return out;
}

const input = Number(process.argv[2]?.trim() || 200);
const runs = Number(process.env.BENCH_ITERS) || 0;
let output, iteration = 0;
do {
  const start = process.hrtime.bigint();
  output = solve(input);
  if (runs) process.stderr.write(`ITER_NS ${process.hrtime.bigint() - start}\n`);
} while (++iteration < runs);
process.stdout.write(output);
