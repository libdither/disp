function solve(n) {
  if (n <= 0) return "";
  let head = null;
  let tail = null;
  let found = 0;
  let cand = 2;
  const out = new Array(n);
  while (found < n) {
    let passed = true;
    for (let cur = head; cur !== null; cur = cur.next) {
      if (cand % cur.prime === 0) {
        passed = false;
        break;
      }
    }
    if (passed) {
      out[found] = String(cand);
      const node = { prime: cand, next: null };
      if (tail !== null) {
        tail.next = node;
      } else {
        head = node;
      }
      tail = node;
      found++;
    }
    cand++;
  }
  return out.join("\n") + "\n";
}

const arg = process.argv[2];
const n = arg !== undefined && arg !== "" ? (parseInt(arg, 10) || 0) : 100;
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
