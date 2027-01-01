function sortBy(order, out, rank, shift, classes) {
  const counts = new Uint32Array(classes + 1);
  for (const i of order) counts[rank[i + shift]]++;
  let start = 0;
  for (let i = 0; i <= classes; i++) {
    const size = counts[i];
    counts[i] = start;
    start += size;
  }
  for (const i of order) out[counts[rank[i + shift]]++] = i;
}

function solve(n) {
  const text = new Uint32Array(2 * n + 1);
  const sa = new Uint32Array(n), tmp = new Uint32Array(n);
  let state = 42;
  for (let i = 0; i < n; i++) {
    state = (Math.imul(1664525, state) + 1013904223) >>> 0;
    text[i] = 1 + (state >>> 30);
    sa[i] = i;
  }

  let rank = text, classes = 4;
  for (let span = 1; ; span *= 2) {
    sortBy(sa, tmp, rank, span, classes);
    sortBy(tmp, sa, rank, 0, classes);
    const next = new Uint32Array(text.length);
    classes = 0;
    let prev = -1;
    for (const i of sa) {
      if (prev < 0 || rank[i] !== rank[prev] || rank[i + span] !== rank[prev + span]) classes++;
      next[i] = classes;
      prev = i;
    }
    rank = next;
    if (classes === n) break;
  }

  const lcp = new Uint32Array(n);
  let k = 0;
  for (let i = 0; i < n; i++) {
    const r = rank[i] - 1;
    if (!r) {
      k = 0;
      continue;
    }
    const j = sa[r - 1];
    while (text[i + k] === text[j + k]) k++;
    lcp[r] = k;
    if (k) k--;
  }

  let hash = 0, total = 0, longest = 0;
  for (let r = 0; r < n; r++) {
    const i = sa[r], len = lcp[r];
    if (rank[i] !== r + 1 || (!r && len)) throw Error("invalid rank");
    if (r) {
      const j = sa[r - 1];
      if (text[j] > text[i] || (text[j] === text[i] && rank[j + 1] >= rank[i + 1])) {
        throw Error("invalid suffix order");
      }
      if (j + len > n || i + len > n || text[j + len] >= text[i + len]) throw Error("invalid LCP");
    }
    hash = (257 * hash + i + 1) % 1000000007;
    total += len;
    longest = Math.max(longest, len);
  }
  return [hash, total, longest].join(" ") + "\n";
}

const arg = process.argv[2];
const n = arg !== undefined && arg !== "" ? parseInt(arg, 10) : 256;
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
