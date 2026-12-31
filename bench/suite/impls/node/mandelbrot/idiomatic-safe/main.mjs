function inMandelbrot(cr, ci) {
  let zr = cr;
  let zi = ci;
  for (let i = 0; i < 49; i++) {
    const tr = zr * zr;
    const ti = zi * zi;
    if (tr + ti > 4.0) {
      return 0;
    }
    zi = (zr + zr) * zi + ci;
    zr = tr - ti + cr;
  }
  return zr * zr + zi * zi <= 4.0 ? 1 : 0;
}

function solve(n) {
  const header = Buffer.from(`P4\n${n} ${n}\n`, "ascii");
  const rowBytes = Math.ceil(n / 8);
  const body = new Uint8Array(n * rowBytes);
  const invN = 2.0 / n;

  let offset = 0;
  for (let y = 0; y < n; y++) {
    const ci = y * invN - 1.0;
    let acc = 0;
    let bits = 0;
    for (let x = 0; x < n; x++) {
      const cr = x * invN - 1.5;
      acc = (acc << 1) | inMandelbrot(cr, ci);
      bits++;
      if (bits === 8) {
        body[offset++] = acc;
        acc = 0;
        bits = 0;
      }
    }
    if (bits > 0) {
      body[offset++] = acc << (8 - bits);
    }
  }
  return Buffer.concat([header, body]);
}

const rawArg = process.argv[2]?.trim();
const parsed = rawArg ? Number.parseInt(rawArg, 10) : 200;
const n = Number.isInteger(parsed) && parsed >= 1 ? parsed : 200;
const iters = Number.parseInt(process.env.BENCH_ITERS ?? "0", 10);
if (Number.isInteger(iters) && iters > 0) {
  let out;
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
