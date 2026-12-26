function mulAv(u, out, n) {
  for (let i = 0; i < n; i++) {
    let s = 0.0;
    for (let j = 0; j < n; j++) {
      const ij = i + j;
      s += (1.0 / (ij * (ij + 1) * 0.5 + i + 1)) * u[j];
    }
    out[i] = s;
  }
}

function mulAtv(u, out, n) {
  for (let i = 0; i < n; i++) {
    let s = 0.0;
    for (let j = 0; j < n; j++) {
      const ij = i + j;
      s += (1.0 / (ij * (ij + 1) * 0.5 + j + 1)) * u[j];
    }
    out[i] = s;
  }
}

function mulAtAv(u, out, tmp, n) {
  mulAv(u, tmp, n);
  mulAtv(tmp, out, n);
}

function solve(n) {
  const u = new Float64Array(n);
  const v = new Float64Array(n);
  const tmp = new Float64Array(n);
  u.fill(1.0);

  for (let i = 0; i < 10; i++) {
    mulAtAv(u, v, tmp, n);
    mulAtAv(v, u, tmp, n);
  }

  let vBv = 0.0;
  let vv = 0.0;
  for (let i = 0; i < n; i++) {
    const vi = v[i];
    vBv += u[i] * vi;
    vv += vi * vi;
  }
  return `${Math.sqrt(vBv / vv).toFixed(9)}\n`;
}

const arg = process.argv[2];
const n = arg !== undefined && arg !== "" ? parseInt(arg, 10) : 100;
const rawIters = process.env.BENCH_ITERS;
const iters = rawIters ? parseInt(rawIters, 10) : 0;
if (Number.isInteger(iters) && iters > 0) {
  let out = "";
  for (let i = 0; i < iters; i++) {
    const t0 = process.hrtime.bigint();
    out = solve(n);
    const dt = process.hrtime.bigint() - t0;
    process.stderr.write(`ITER_NS ${dt}\n`);
  }
  process.stdout.write(out);
} else {
  process.stdout.write(solve(n));
}
