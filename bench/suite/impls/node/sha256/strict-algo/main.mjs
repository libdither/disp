const K = [
  0x428a2f98,
  0x71374491,
  0xb5c0fbcf,
  0xe9b5dba5,
  0x3956c25b,
  0x59f111f1,
  0x923f82a4,
  0xab1c5ed5,
  0xd807aa98,
  0x12835b01,
  0x243185be,
  0x550c7dc3,
  0x72be5d74,
  0x80deb1fe,
  0x9bdc06a7,
  0xc19bf174,
  0xe49b69c1,
  0xefbe4786,
  0x0fc19dc6,
  0x240ca1cc,
  0x2de92c6f,
  0x4a7484aa,
  0x5cb0a9dc,
  0x76f988da,
  0x983e5152,
  0xa831c66d,
  0xb00327c8,
  0xbf597fc7,
  0xc6e00bf3,
  0xd5a79147,
  0x06ca6351,
  0x14292967,
  0x27b70a85,
  0x2e1b2138,
  0x4d2c6dfc,
  0x53380d13,
  0x650a7354,
  0x766a0abb,
  0x81c2c92e,
  0x92722c85,
  0xa2bfe8a1,
  0xa81a664b,
  0xc24b8b70,
  0xc76c51a3,
  0xd192e819,
  0xd6990624,
  0xf40e3585,
  0x106aa070,
  0x19a4c116,
  0x1e376c08,
  0x2748774c,
  0x34b0bcb5,
  0x391c0cb3,
  0x4ed8aa4a,
  0x5b9cca4f,
  0x682e6ff3,
  0x748f82ee,
  0x78a5636f,
  0x84c87814,
  0x8cc70208,
  0x90befffa,
  0xa4506ceb,
  0xbef9a3f7,
  0xc67178f2,
];
function ror(x, n) {
  return (x >>> n) | (x << (32 - n));
}
function solve(n) {
  const digest = new Uint32Array([
      0x6a09e667,
      0xbb67ae85,
      0x3c6ef372,
      0xa54ff53a,
      0x510e527f,
      0x9b05688c,
      0x1f83d9ab,
      0x5be0cd19,
    ]),
    w = new Uint32Array(64);
  let state = 0x12345678;
  for (let block = 0; block <= 16 * n; block++) {
    if (block === 16 * n) {
      w.fill(0);
      w[0] = 0x80000000;
      w[14] = Math.floor(n * 8192 / 2 ** 32);
      w[15] = n * 8192;
    } else {
      for (let i = 0; i < 16; i++) {
        w[i] = state = (Math.imul(1664525, state) + 1013904223) >>> 0;
      }
    }
    for (let i = 16; i < 64; i++) {
      const x = w[i - 15], y = w[i - 2];
      const s0 = ror(x, 7) ^ ror(x, 18) ^ (x >>> 3),
        s1 = ror(y, 17) ^ ror(y, 19) ^ (y >>> 10);
      w[i] = w[i - 16] + s0 + w[i - 7] + s1;
    }
    let [a, b, c, d, e, f, g, h] = digest;
    for (let i = 0; i < 64; i++) {
      const s1 = ror(e, 6) ^ ror(e, 11) ^ ror(e, 25);
      const t1 = h + s1 + ((e & f) ^ (~e & g)) + K[i] + w[i];
      const s0 = ror(a, 2) ^ ror(a, 13) ^ ror(a, 22);
      const t2 = s0 + ((a & b) ^ (a & c) ^ (b & c));
      h = g;
      g = f;
      f = e;
      e = (d + t1) >>> 0;
      d = c;
      c = b;
      b = a;
      a = (t1 + t2) >>> 0;
    }
    const words = [a, b, c, d, e, f, g, h];
    for (let i = 0; i < 8; i++) digest[i] += words[i];
  }
  return Array.from(digest, (x) => x.toString(16).padStart(8, "0")).join("") +
    "\n";
}

const arg = process.argv[2];
const n = arg !== undefined && arg !== "" ? parseInt(arg, 10) : 64;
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
