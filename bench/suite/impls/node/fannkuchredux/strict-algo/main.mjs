function solve(n) {
  if (n <= 1) {
    return `0\nPfannkuchen(${n}) = 0\n`;
  }
  const perm = new Int32Array(n);
  const perm1 = new Int32Array(n);
  const count = new Int32Array(n);
  for (let i = 0; i < n; i++) {
    perm1[i] = i;
  }

  let maxFlips = 0;
  let checksum = 0;
  let sign = 1;
  let r = n;

  while (true) {
    while (r !== 1) {
      count[r - 1] = r;
      r--;
    }
    for (let i = 0; i < n; i++) {
      perm[i] = perm1[i];
    }

    let flips = 0;
    let k = perm[0];
    while (k !== 0) {
      const k2 = (k + 1) >> 1;
      for (let i = 0; i < k2; i++) {
        const tmp = perm[i];
        perm[i] = perm[k - i];
        perm[k - i] = tmp;
      }
      flips++;
      k = perm[0];
    }

    if (flips > maxFlips) {
      maxFlips = flips;
    }
    checksum += sign * flips;
    sign = -sign;

    while (true) {
      if (r === n) {
        return `${checksum}\nPfannkuchen(${n}) = ${maxFlips}\n`;
      }
      const perm0 = perm1[0];
      let i = 0;
      while (i < r) {
        const j = i + 1;
        perm1[i] = perm1[j];
        i = j;
      }
      perm1[r] = perm0;
      count[r]--;
      if (count[r] > 0) {
        break;
      }
      r++;
    }
  }
}

const rawArg = process.argv[2]?.trim();
const parsed = rawArg ? parseInt(rawArg, 10) : 7;
const n = Number.isInteger(parsed) ? parsed : 7;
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
