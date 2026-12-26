const IM = 139968;
const IA = 3877;
const IC = 29573;
const LINE_LEN = 60;

const ALU = Buffer.from(
  "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA",
  "ascii"
);
const ALU_EXT = Buffer.concat([ALU, ALU.subarray(0, LINE_LEN)]);

const HDR_ONE = Buffer.from(">ONE Homo sapiens alu\n", "ascii");
const HDR_TWO = Buffer.from(">TWO IUB ambiguity codes\n", "ascii");
const HDR_THREE = Buffer.from(">THREE Homo sapiens frequency\n", "ascii");

function makeCumulative(entries) {
  const chars = new Uint8Array(entries.length);
  const probs = new Float64Array(entries.length);
  let cum = 0.0;
  for (let i = 0; i < entries.length; i++) {
    chars[i] = entries[i][0].charCodeAt(0);
    cum += entries[i][1];
    probs[i] = i === entries.length - 1 ? 2.0 : cum;
  }
  return { chars, probs };
}

const IUB = makeCumulative([
  ["a", 0.27],
  ["c", 0.12],
  ["g", 0.12],
  ["t", 0.27],
  ["B", 0.02],
  ["D", 0.02],
  ["H", 0.02],
  ["K", 0.02],
  ["M", 0.02],
  ["N", 0.02],
  ["R", 0.02],
  ["S", 0.02],
  ["V", 0.02],
  ["W", 0.02],
  ["Y", 0.02],
]);

const HOMOSAPIENS = makeCumulative([
  ["a", 0.3029549426680],
  ["c", 0.1979883004921],
  ["g", 0.1975473066391],
  ["t", 0.3015094502008],
]);

function sectionBytes(count) {
  return count === 0 ? 0 : count + Math.floor((count + LINE_LEN - 1) / LINE_LEN);
}

function writeRepeat(out, pos, count) {
  const aluLen = ALU.length;
  let aPos = 0;
  let rem = count;
  while (rem > 0) {
    const m = rem >= LINE_LEN ? LINE_LEN : rem;
    ALU_EXT.copy(out, pos, aPos, aPos + m);
    pos += m;
    out[pos++] = 10;
    aPos += m;
    if (aPos >= aluLen) aPos -= aluLen;
    rem -= m;
  }
  return pos;
}

function writeRandom(out, pos, chars, probs, count, seed) {
  let rem = count;
  while (rem > 0) {
    const m = rem >= LINE_LEN ? LINE_LEN : rem;
    for (let i = 0; i < m; i++) {
      seed = (seed * IA + IC) % IM;
      const r = seed / IM;
      let j = 0;
      while (r >= probs[j]) j++;
      out[pos++] = chars[j];
    }
    out[pos++] = 10;
    rem -= m;
  }
  return [pos, seed];
}

function solve(n) {
  const c1 = 2 * n;
  const c2 = 3 * n;
  const c3 = 5 * n;
  const total =
    HDR_ONE.length +
    sectionBytes(c1) +
    HDR_TWO.length +
    sectionBytes(c2) +
    HDR_THREE.length +
    sectionBytes(c3);

  const out = Buffer.allocUnsafe(total);
  let pos = 0;

  HDR_ONE.copy(out, pos);
  pos += HDR_ONE.length;
  pos = writeRepeat(out, pos, c1);

  HDR_TWO.copy(out, pos);
  pos += HDR_TWO.length;
  let seed = 42;
  [pos, seed] = writeRandom(out, pos, IUB.chars, IUB.probs, c2, seed);

  HDR_THREE.copy(out, pos);
  pos += HDR_THREE.length;
  [pos] = writeRandom(out, pos, HOMOSAPIENS.chars, HOMOSAPIENS.probs, c3, seed);

  return out;
}

const arg = process.argv[2];
const n = arg !== undefined && arg !== "" ? parseInt(arg, 10) : 1000;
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
