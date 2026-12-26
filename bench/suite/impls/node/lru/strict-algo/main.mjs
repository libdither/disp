const CAP = 256;
const KEY_SPACE = 512;
const KEY_MASK = 511;

const LCG_A_HI = 0x5851f42d;
const LCG_A_LO = 0x4c957f2d;
const LCG_A_LO1 = 0x4c95;
const LCG_A_LO0 = 0x7f2d;
const LCG_C_HI = 0x14057b7e;
const LCG_C_LO = 0xf767814f;

function solve(n) {
  const prev = new Int32Array(KEY_SPACE);
  const next = new Int32Array(KEY_SPACE);
  const vals = new Uint32Array(KEY_SPACE);
  const present = new Uint8Array(KEY_SPACE);
  prev.fill(-1);
  next.fill(-1);

  let head = -1;
  let tail = -1;
  let size = 0;

  let sHi = 0x12345678;
  let sLo = 0x9abcdef0;
  let cHi = 0xcbf29ce4;
  let cLo = 0x84222325;

  let hits = 0;
  let misses = 0;
  let evictions = 0;

  for (let step = 0; step < n; step++) {
    // state = (state * LCG_A + LCG_C) mod 2^64
    const s0 = sLo & 0xffff;
    const s1 = sLo >>> 16;
    const p00 = s0 * LCG_A_LO0;
    const p01 = s0 * LCG_A_LO1;
    const p10 = s1 * LCG_A_LO0;
    const p11 = s1 * LCG_A_LO1;
    const mid = (p00 >>> 16) + (p01 & 0xffff) + (p10 & 0xffff);
    const mulLo = ((p00 & 0xffff) | (mid << 16)) >>> 0;
    const mulHi =
      (p11 +
        (p01 >>> 16) +
        (p10 >>> 16) +
        (mid >>> 16) +
        Math.imul(sHi, LCG_A_LO) +
        Math.imul(sLo, LCG_A_HI)) >>>
      0;
    const sumLo = mulLo + LCG_C_LO;
    sLo = sumLo >>> 0;
    sHi = (mulHi + LCG_C_HI + (sumLo >= 0x100000000 ? 1 : 0)) >>> 0;

    const op = sHi % 10;
    const key = (sLo >>> 16) & KEY_MASK;

    if (op < 6) {
      if (present[key] !== 0) {
        if (key !== head) {
          const p = prev[key];
          const nx = next[key];
          if (p !== -1) next[p] = nx;
          if (nx !== -1) prev[nx] = p;
          else tail = p;
          prev[key] = -1;
          next[key] = head;
          if (head !== -1) prev[head] = key;
          head = key;
        }
        hits++;
        cLo = (cLo ^ vals[key]) >>> 0;
      } else {
        misses++;
        cLo = (cLo ^ (key + 1)) >>> 0;
      }
      // checksum *= FNV_PRIME (0x00000100000001B3) mod 2^64
      const fp00 = (cLo & 0xffff) * 435;
      const fmid = (fp00 >>> 16) + (cLo >>> 16) * 435;
      const nextCHi = ((fmid >>> 16) + Math.imul(cHi, 435) + (cLo << 8)) >>> 0;
      cLo = ((fp00 & 0xffff) | (fmid << 16)) >>> 0;
      cHi = nextCHi;
    } else {
      const val = (((sHi << 24) | (sLo >>> 8)) ^ step) >>> 0;
      if (present[key] !== 0) {
        vals[key] = val;
        if (key !== head) {
          const p = prev[key];
          const nx = next[key];
          if (p !== -1) next[p] = nx;
          if (nx !== -1) prev[nx] = p;
          else tail = p;
          prev[key] = -1;
          next[key] = head;
          if (head !== -1) prev[head] = key;
          head = key;
        }
      } else {
        if (size === CAP) {
          const old = tail;
          present[old] = 0;
          const p = prev[old];
          tail = p;
          if (p !== -1) next[p] = -1;
          else head = -1;
          prev[old] = -1;
          next[old] = -1;
          size--;
          evictions++;
        }
        present[key] = 1;
        vals[key] = val;
        prev[key] = -1;
        next[key] = head;
        if (head !== -1) prev[head] = key;
        else tail = key;
        head = key;
        size++;
      }
    }
  }

  for (let cur = head; cur !== -1; cur = next[cur]) {
    cHi = (cHi ^ cur) >>> 0;
    cLo = (cLo ^ vals[cur]) >>> 0;
    const fp00 = (cLo & 0xffff) * 435;
    const fmid = (fp00 >>> 16) + (cLo >>> 16) * 435;
    const nextCHi = ((fmid >>> 16) + Math.imul(cHi, 435) + (cLo << 8)) >>> 0;
    cLo = ((fp00 & 0xffff) | (fmid << 16)) >>> 0;
    cHi = nextCHi;
  }

  const hex = `${cHi.toString(16).padStart(8, "0")}${cLo.toString(16).padStart(8, "0")}`;
  return `${hits} ${misses} ${evictions} ${size} ${hex}\n`;
}

const arg = process.argv[2];
const n = arg !== undefined && arg !== "" ? parseInt(arg, 10) : 2000;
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
