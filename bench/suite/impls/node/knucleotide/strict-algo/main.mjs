const BASE_MAP = new Uint8Array(256);
BASE_MAP.fill(255);
BASE_MAP[65] = 0;
BASE_MAP[97] = 0;
BASE_MAP[67] = 1;
BASE_MAP[99] = 1;
BASE_MAP[71] = 2;
BASE_MAP[103] = 2;
BASE_MAP[84] = 3;
BASE_MAP[116] = 3;

const BASES = ["A", "C", "G", "T"];
const QUERIES = ["GGT", "GGTA", "GGTATT", "GGTATTTTAATT", "GGTATTTTAATTTATAGT"];
const LO30_MASK = 0x3fffffff;

function packPattern(pat) {
  let hi = 0;
  let lo = 0;
  for (let i = 0; i < pat.length; i++) {
    const code = BASE_MAP[pat.charCodeAt(i)];
    hi = (hi << 2) | (lo >>> 28);
    lo = ((lo << 2) | code) & LO30_MASK;
  }
  return [hi, lo];
}

const QUERY_SPECS = QUERIES.map((q) => {
  const [hi, lo] = packPattern(q);
  return { str: q, k: q.length, hi, lo };
});

function extractThree(input) {
  const len = input.length;
  let pos = 0;
  let start = -1;

  while (pos < len) {
    const idx = input.indexOf(62, pos);
    if (idx === -1) break;
    if (idx > 0 && input[idx - 1] !== 10 && input[idx - 1] !== 13) {
      pos = idx + 1;
      continue;
    }
    if (
      idx + 6 <= len &&
      input[idx + 1] === 84 &&
      input[idx + 2] === 72 &&
      input[idx + 3] === 82 &&
      input[idx + 4] === 69 &&
      input[idx + 5] === 69
    ) {
      const nl = input.indexOf(10, idx + 6);
      const cr = input.indexOf(13, idx + 6);
      if (cr !== -1 && (nl === -1 || cr < nl)) {
        start = cr + 1 < len && input[cr + 1] === 10 ? cr + 2 : cr + 1;
      } else {
        start = nl === -1 ? len : nl + 1;
      }
      break;
    }
    pos = idx + 1;
  }

  if (start === -1 || start >= len) {
    return new Uint8Array(0);
  }

  let end = len;
  let scan = start;
  while (scan < len) {
    const idx = input.indexOf(62, scan);
    if (idx === -1) break;
    if (idx === start || input[idx - 1] === 10 || input[idx - 1] === 13) {
      end = idx;
      break;
    }
    scan = idx + 1;
  }

  const seq = new Uint8Array(end - start);
  let seqLen = 0;
  for (let i = start; i < end; i++) {
    const code = BASE_MAP[input[i]];
    if (code !== 255) {
      seq[seqLen++] = code;
    }
  }
  return seq.subarray(0, seqLen);
}

function nextPow2(v) {
  let p = 64;
  while (p < v) p <<= 1;
  return p;
}

function hashKey(hi, lo) {
  let h = Math.imul(lo ^ Math.imul(hi, 0x9e3779b1), 0x85ebca6b);
  h = Math.imul(h ^ (h >>> 13), 0xc2b2ae35);
  return h ^ (h >>> 16);
}

function countKmerQuery(seq, k, patHi, patLo) {
  const n = seq.length;
  if (n < k) return 0;

  const maxDistinct = k <= 10 ? 1 << (2 * k) : Math.min(n - k + 1, 1 << 22);
  let cap = nextPow2(Math.min(maxDistinct * 2, 1 << 23));
  let mask = cap - 1;
  let limit = (cap * 7) >>> 3;
  let keysLo = new Int32Array(cap);
  let keysHi = new Uint8Array(cap);
  let counts = new Int32Array(cap);
  let used = 0;

  const loMask = k >= 15 ? LO30_MASK : (1 << (2 * k)) - 1;
  const hiMask = k > 15 ? (1 << (2 * (k - 15))) - 1 : 0;

  let hi = 0;
  let lo = 0;
  for (let i = 0; i < k - 1; i++) {
    hi = ((hi << 2) | (lo >>> 28)) & hiMask;
    lo = ((lo << 2) | seq[i]) & loMask;
  }

  for (let i = k - 1; i < n; i++) {
    hi = ((hi << 2) | (lo >>> 28)) & hiMask;
    lo = ((lo << 2) | seq[i]) & loMask;

    let slot = hashKey(hi, lo) & mask;
    while (true) {
      const c = counts[slot];
      if (c === 0) {
        keysLo[slot] = lo;
        keysHi[slot] = hi;
        counts[slot] = 1;
        used++;
        if (used >= limit) {
          const oldCap = cap;
          const oldLo = keysLo;
          const oldHi = keysHi;
          const oldCnt = counts;
          cap <<= 1;
          mask = cap - 1;
          limit = (cap * 7) >>> 3;
          keysLo = new Int32Array(cap);
          keysHi = new Uint8Array(cap);
          counts = new Int32Array(cap);
          for (let j = 0; j < oldCap; j++) {
            const oc = oldCnt[j];
            if (oc !== 0) {
              const olo = oldLo[j];
              const ohi = oldHi[j];
              let ns = hashKey(ohi, olo) & mask;
              while (counts[ns] !== 0) ns = (ns + 1) & mask;
              keysLo[ns] = olo;
              keysHi[ns] = ohi;
              counts[ns] = oc;
            }
          }
        }
        break;
      }
      if (keysLo[slot] === lo && keysHi[slot] === hi) {
        counts[slot] = c + 1;
        break;
      }
      slot = (slot + 1) & mask;
    }
  }

  let slot = hashKey(patHi, patLo) & mask;
  while (true) {
    const c = counts[slot];
    if (c === 0) return 0;
    if (keysLo[slot] === patLo && keysHi[slot] === patHi) return c;
    slot = (slot + 1) & mask;
  }
}

function fmtPctHalfUp(cnt, total) {
  const t = BigInt(total);
  const val = (200000n * BigInt(cnt) + t) / (2n * t);
  const ip = val / 1000n;
  const fp = val % 1000n;
  return `${ip}.${String(fp).padStart(3, "0")}`;
}

function solve(input) {
  const seq = extractThree(input);
  const n = seq.length;

  const c1 = new Int32Array(4);
  for (let i = 0; i < n; i++) {
    c1[seq[i]]++;
  }

  const e1 = [
    { key: "A", cnt: c1[0] },
    { key: "C", cnt: c1[1] },
    { key: "G", cnt: c1[2] },
    { key: "T", cnt: c1[3] },
  ];
  e1.sort((a, b) => b.cnt - a.cnt || (a.key < b.key ? -1 : a.key > b.key ? 1 : 0));

  const c2 = new Int32Array(16);
  if (n >= 2) {
    let prev = seq[0];
    for (let i = 1; i < n; i++) {
      const cur = seq[i];
      c2[(prev << 2) | cur]++;
      prev = cur;
    }
  }

  const e2 = [];
  for (let a = 0; a < 4; a++) {
    for (let b = 0; b < 4; b++) {
      e2.push({ key: BASES[a] + BASES[b], cnt: c2[(a << 2) | b] });
    }
  }
  e2.sort((a, b) => b.cnt - a.cnt || (a.key < b.key ? -1 : a.key > b.key ? 1 : 0));

  const out = [];
  const denom1 = n > 0 ? n : 1;
  for (let i = 0; i < 4; i++) {
    out.push(`${e1[i].key} ${fmtPctHalfUp(e1[i].cnt, denom1)}\n`);
  }
  out.push("\n");

  const denom2 = n > 1 ? n - 1 : 1;
  for (let i = 0; i < 16; i++) {
    out.push(`${e2[i].key} ${fmtPctHalfUp(e2[i].cnt, denom2)}\n`);
  }
  out.push("\n");

  for (let i = 0; i < QUERY_SPECS.length; i++) {
    const q = QUERY_SPECS[i];
    const cnt = countKmerQuery(seq, q.k, q.hi, q.lo);
    out.push(`${cnt}\t${q.str}\n`);
  }
  return out.join("");
}

const input = globalThis.std
  ? new Buffer(std.in.readAsArrayBuffer())
  : (await import("node:fs")).readFileSync(0);
const rawIters = process.env.BENCH_ITERS;
const iters = rawIters ? parseInt(rawIters, 10) : 0;
if (Number.isInteger(iters) && iters > 0) {
  let out = "";
  for (let i = 0; i < iters; i++) {
    const t0 = process.hrtime.bigint();
    out = solve(input);
    const dt = process.hrtime.bigint() - t0;
    process.stderr.write(`ITER_NS ${dt}\n`);
  }
  process.stdout.write(out);
} else {
  process.stdout.write(solve(input));
}
