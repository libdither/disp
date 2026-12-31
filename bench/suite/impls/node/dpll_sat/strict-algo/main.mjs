function search(clauses, assigned, truth) {
  for (;;) {
    const before = assigned;
    for (const [vars, positive] of clauses) {
      if (~(truth ^ positive) & assigned & vars) continue;
      const free = vars & ~assigned;
      if (!free) return -1;
      if (!(free & (free - 1))) {
        assigned |= free;
        truth |= free & positive;
      }
    }
    if (before === assigned) break;
  }
  if (assigned === (1 << 30) - 1) return truth;
  const bit = (assigned + 1) & ~assigned;
  const model = search(clauses, assigned | bit, truth);
  return model < 0 ? search(clauses, assigned | bit, truth | bit) : model;
}
function solve(n) {
  let state = 0x123456789abcdef0n, h = 0xcbf29ce484222325n, sat = 0;
  for (let j = 0; j < n; j++) {
    const clauses = [];
    for (let i = 0; i < 130; i++) {
      let vars = 0, positive = 0;
      for (let k = 0; k < 3;) {
        state = BigInt.asUintN(
          64,
          state * 6364136223846793005n + 1442695040888963407n,
        );
        const word = Number(state >> 32n), bit = 1 << ((word >>> 1) % 30);
        if (vars & bit) continue;
        vars |= bit;
        if (word & 1) positive |= bit;
        k++;
      }
      clauses.push([vars, positive]);
    }
    const model = search(clauses, 0, 0);
    if (model < 0) continue;
    sat++;
    for (let i = 0; i < 30; i++) {
      h = BigInt.asUintN(64, (h ^ BigInt((model >> i) & 1)) * 1099511628211n);
    }
  }
  return sat + " " + (n - sat) + " " + h.toString(16).padStart(16, "0") + "\n";
}

const arg = process.argv[2];
const n = arg !== undefined && arg !== "" ? parseInt(arg, 10) : 20;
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
