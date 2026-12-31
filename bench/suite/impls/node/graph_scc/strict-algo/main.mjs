class Heap {
  items = [];
  push(x) {
    const a = this.items;
    let i = a.length;
    while (i > 0) {
      const p = (i - 1) >> 1;
      if (a[p].d <= x.d) break;
      a[i] = a[p];
      i = p;
    }
    a[i] = x;
  }
  pop() {
    const a = this.items, root = a[0], last = a.pop();
    if (!a.length) return root;
    let i = 0;
    while (2 * i + 1 < a.length) {
      let child = 2 * i + 1;
      if (child + 1 < a.length && a[child + 1].d < a[child].d) child++;
      if (last.d <= a[child].d) break;
      a[i] = a[child];
      i = child;
    }
    a[i] = last;
    return root;
  }
}
function tarjan(edges) {
  const n = edges.length,
    index = new Int32Array(n),
    low = new Int32Array(n),
    active = new Uint8Array(n),
    cursor = new Int32Array(n);
  const stack = [], frames = [];
  let count = 0, largest = 0, clock = 0;
  for (let root = 0; root < n; root++) {
    if (index[root]) continue;
    frames.push(root);
    while (frames.length) {
      const u = frames[frames.length - 1];
      if (!index[u]) {
        low[u] = index[u] = ++clock;
        active[u] = 1;
        stack.push(u);
      }
      if (cursor[u] < edges[u].length) {
        const [v] = edges[u][cursor[u]++];
        if (!index[v]) frames.push(v);
        else if (active[v]) low[u] = Math.min(low[u], index[v]);
        continue;
      }
      frames.pop();
      if (frames.length) {
        const p = frames[frames.length - 1];
        low[p] = Math.min(low[p], low[u]);
      }
      if (low[u] === index[u]) {
        count++;
        const start = stack.length;
        for (;;) {
          const v = stack.pop();
          active[v] = 0;
          if (v === u) break;
        }
        largest = Math.max(largest, start - stack.length);
      }
    }
  }
  return [count, largest];
}
function solve(n) {
  let state = 0x123456789abcdef0n;
  function draw(m) {
    state ^= BigInt.asUintN(64, state << 13n);
    state ^= state >> 7n;
    state ^= BigInt.asUintN(64, state << 17n);
    return Number(state % BigInt(m));
  }
  const edges = Array.from({ length: n }, () => []);
  for (let i = 0; i < 3 * n; i++) {
    edges[draw(n)].push([draw(n), draw(1000) + 1]);
  }
  const [count, largest] = tarjan(edges);
  const dist = new Float64Array(n).fill(Infinity), heap = new Heap();
  dist[0] = 0;
  heap.push({ u: 0, d: 0 });
  let reachable = 0, sum = 0n;
  while (heap.items.length) {
    const { u, d } = heap.pop();
    if (d !== dist[u]) continue;
    reachable++;
    sum += BigInt(d);
    for (const [v, w] of edges[u]) {
      if (d + w < dist[v]) {
        dist[v] = d + w;
        heap.push({ u: v, d: d + w });
      }
    }
  }
  return [
    count,
    largest,
    reachable,
    BigInt.asUintN(64, sum).toString(16).padStart(16, "0"),
  ].join(" ") + "\n";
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
