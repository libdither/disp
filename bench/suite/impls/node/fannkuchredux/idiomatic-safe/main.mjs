function countFlips(perm1, perm, n) {
  for (let i = 0; i < n; i++) {
    perm[i] = perm1[i];
  }
  let flips = 0;
  for (let k = perm[0]; k !== 0; k = perm[0]) {
    for (let lo = 0, hi = k; lo < hi; lo++, hi--) {
      const tmp = perm[lo];
      perm[lo] = perm[hi];
      perm[hi] = tmp;
    }
    flips++;
  }
  return flips;
}

function solve(n) {
  if (n <= 1) {
    return `0\nPfannkuchen(${n}) = 0\n`;
  }
  const perm1 = Array.from({ length: n }, (_, i) => i);
  const perm = new Array(n).fill(0);
  const count = new Array(n).fill(0);

  let maxFlips = 0;
  let checksum = 0;
  let sign = 1;
  let r = n;

  while (true) {
    while (r > 1) {
      count[r - 1] = r;
      r--;
    }
    const flips = countFlips(perm1, perm, n);
    if (flips > maxFlips) {
      maxFlips = flips;
    }
    checksum += sign * flips;
    sign = -sign;

    while (true) {
      if (r === n) {
        return `${checksum}\nPfannkuchen(${n}) = ${maxFlips}\n`;
      }
      const first = perm1[0];
      for (let i = 0; i < r; i++) {
        perm1[i] = perm1[i + 1];
      }
      perm1[r] = first;
      count[r]--;
      if (count[r] > 0) {
        break;
      }
      r++;
    }
  }
}

const rawArg = process.argv[2]?.trim();
const parsed = rawArg ? Number.parseInt(rawArg, 10) : 7;
const n = Number.isInteger(parsed) ? parsed : 7;
const iters = Number.parseInt(process.env.BENCH_ITERS ?? "0", 10);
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
