function solve(n) {
  const header = Buffer.from(`P4\n${n} ${n}\n`, "ascii");
  const rowBytes = Math.ceil(n / 8);
  const out = Buffer.allocUnsafe(header.length + n * rowBytes);
  header.copy(out, 0);

  const invN = 2.0 / n;
  const crTable = new Float64Array(n);
  for (let x = 0; x < n; x++) {
    crTable[x] = x * invN - 1.5;
  }

  let pos = header.length;
  for (let y = 0; y < n; y++) {
    const ci = y * invN - 1.0;
    let byteAcc = 0;
    let bitNum = 0;
    for (let x = 0; x < n; x++) {
      const cr = crTable[x];
      let zr = cr;
      let zi = ci;
      let bit = 1;
      for (let iter = 0; iter < 49; iter++) {
        const tr = zr * zr;
        const ti = zi * zi;
        if (tr + ti > 4.0) {
          bit = 0;
          break;
        }
        zi = (zr + zr) * zi + ci;
        zr = tr - ti + cr;
      }
      if (bit === 1 && zr * zr + zi * zi > 4.0) {
        bit = 0;
      }
      byteAcc = (byteAcc << 1) | bit;
      bitNum++;
      if (bitNum === 8) {
        out[pos++] = byteAcc;
        byteAcc = 0;
        bitNum = 0;
      }
    }
    if (bitNum > 0) {
      out[pos++] = byteAcc << (8 - bitNum);
    }
  }
  return out;
}

const rawArg = process.argv[2]?.trim();
const parsed = rawArg ? parseInt(rawArg, 10) : 200;
const n = Number.isInteger(parsed) && parsed >= 1 ? parsed : 200;
const rawIters = process.env.BENCH_ITERS;
const iters = rawIters ? parseInt(rawIters, 10) : 0;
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
