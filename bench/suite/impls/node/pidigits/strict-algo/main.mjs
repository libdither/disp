function solve(n) {
  let acc = 0n;
  let den = 1n;
  let num = 1n;
  let k = 0n;
  let i = 0;
  let col = 0;
  let line = "";
  const out = [];

  while (i < n) {
    k += 1n;
    const k2 = (k << 1n) + 1n;
    acc += num << 1n;
    acc *= k2;
    den *= k2;
    num *= k;
    if (num > acc) continue;

    const tmp = num * 3n + acc;
    const d3 = tmp / den;
    const d4 = (tmp + num) / den;
    if (d3 !== d4) continue;

    line += String(d3);
    i++;
    col++;
    if (col === 10) {
      out.push(`${line}\t:${i}\n`);
      line = "";
      col = 0;
    }

    acc -= den * d3;
    acc *= 10n;
    num *= 10n;
  }

  if (col > 0) {
    out.push(`${line.padEnd(10, " ")}\t:${i}\n`);
  }
  return out.join("");
}

const arg = process.argv[2];
const n = arg !== undefined && arg !== "" ? parseInt(arg, 10) : 30;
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
