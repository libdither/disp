const PI = 3.141592653589793;
const SOLAR_MASS = 4.0 * PI * PI;
const DAYS_PER_YEAR = 365.24;
const DT = 0.01;
const NUM_BODIES = 5;

function initState() {
  // Flat layout: body i at i*7 + {0:x, 1:y, 2:z, 3:vx, 4:vy, 5:vz, 6:mass}
  const s = new Float64Array(NUM_BODIES * 7);
  // Sun
  s[6] = SOLAR_MASS;
  // Jupiter
  s[7] = 4.84143144246472090e+00;
  s[8] = -1.16032004402742839e+00;
  s[9] = -1.03622044471123109e-01;
  s[10] = 1.66007664274403694e-03 * DAYS_PER_YEAR;
  s[11] = 7.69901118419740425e-03 * DAYS_PER_YEAR;
  s[12] = -6.90460016972063023e-05 * DAYS_PER_YEAR;
  s[13] = 9.54791938424326609e-04 * SOLAR_MASS;
  // Saturn
  s[14] = 8.34336671824457987e+00;
  s[15] = 4.12479856412430479e+00;
  s[16] = -4.03523417114321381e-01;
  s[17] = -2.76742510726862411e-03 * DAYS_PER_YEAR;
  s[18] = 4.99852801234917238e-03 * DAYS_PER_YEAR;
  s[19] = 2.30417297573763929e-05 * DAYS_PER_YEAR;
  s[20] = 2.85885980666130812e-04 * SOLAR_MASS;
  // Uranus
  s[21] = 1.28943695621391310e+01;
  s[22] = -1.51111514016986312e+01;
  s[23] = -2.23307578892655734e-01;
  s[24] = 2.96460137564761618e-03 * DAYS_PER_YEAR;
  s[25] = 2.37847173959480950e-03 * DAYS_PER_YEAR;
  s[26] = -2.96589568540237556e-05 * DAYS_PER_YEAR;
  s[27] = 4.36624404335156298e-05 * SOLAR_MASS;
  // Neptune
  s[28] = 1.53796971148509165e+01;
  s[29] = -2.59193146099879641e+01;
  s[30] = 1.79258772950371181e-01;
  s[31] = 2.68067772490389322e-03 * DAYS_PER_YEAR;
  s[32] = 1.62824170038242295e-03 * DAYS_PER_YEAR;
  s[33] = -9.51592254519715870e-05 * DAYS_PER_YEAR;
  s[34] = 5.15138902046611451e-05 * SOLAR_MASS;

  let px = 0.0;
  let py = 0.0;
  let pz = 0.0;
  for (let i = 7; i < 35; i += 7) {
    const m = s[i + 6];
    px += s[i + 3] * m;
    py += s[i + 4] * m;
    pz += s[i + 5] * m;
  }
  s[3] = -px / SOLAR_MASS;
  s[4] = -py / SOLAR_MASS;
  s[5] = -pz / SOLAR_MASS;
  return s;
}

function energy(s) {
  let e = 0.0;
  for (let i = 0; i < 35; i += 7) {
    const vx = s[i + 3];
    const vy = s[i + 4];
    const vz = s[i + 5];
    const mi = s[i + 6];
    e += 0.5 * mi * (vx * vx + vy * vy + vz * vz);
    for (let j = i + 7; j < 35; j += 7) {
      const dx = s[i] - s[j];
      const dy = s[i + 1] - s[j + 1];
      const dz = s[i + 2] - s[j + 2];
      const dist = Math.sqrt(dx * dx + dy * dy + dz * dz);
      e -= (mi * s[j + 6]) / dist;
    }
  }
  return e;
}

function advance(s, steps) {
  for (let k = 0; k < steps; k++) {
    for (let i = 0; i < 28; i += 7) {
      const xi = s[i];
      const yi = s[i + 1];
      const zi = s[i + 2];
      const mi = s[i + 6];
      for (let j = i + 7; j < 35; j += 7) {
        const dx = xi - s[j];
        const dy = yi - s[j + 1];
        const dz = zi - s[j + 2];
        const d2 = dx * dx + dy * dy + dz * dz;
        const mag = DT / (d2 * Math.sqrt(d2));
        const mj = s[j + 6];
        s[i + 3] -= (dx * mj) * mag;
        s[i + 4] -= (dy * mj) * mag;
        s[i + 5] -= (dz * mj) * mag;
        s[j + 3] += (dx * mi) * mag;
        s[j + 4] += (dy * mi) * mag;
        s[j + 5] += (dz * mi) * mag;
      }
    }
    for (let i = 0; i < 35; i += 7) {
      s[i] += DT * s[i + 3];
      s[i + 1] += DT * s[i + 4];
      s[i + 2] += DT * s[i + 5];
    }
  }
}

function solve(steps) {
  const s = initState();
  const e0 = energy(s);
  advance(s, steps);
  const e1 = energy(s);
  return `${e0.toFixed(9)}\n${e1.toFixed(9)}\n`;
}

const rawArg = process.argv[2]?.trim();
const parsed = rawArg ? parseInt(rawArg, 10) : 1000;
const n = Number.isInteger(parsed) && parsed >= 0 ? parsed : 1000;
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
