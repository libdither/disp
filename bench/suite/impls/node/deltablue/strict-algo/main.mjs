// Reverse the determining path from the edit to the displaced stay.
function redirect(owner, root) {
  const plan = [];
  let prev = root;
  while (owner[root] !== root) {
    const parent = owner[root];
    owner[root] = prev;
    plan.push(parent);
    prev = root;
    root = parent;
  }
  owner[root] = prev;
  return plan;
}

function solve(n) {
  const scale = 3 * n + 1, offset = scale + 1;
  const value = new Float64Array(offset + 1);
  const owner = Int32Array.from({length: offset + 1}, (_, i) => i);
  value[scale] = 10;
  value[offset] = 1000;
  for (let i = 0; i < n; i++) {
    owner[i] = i + 1;
    const src = n + i + 1;
    value[src] = i + 1;
    owner[src + n] = src;
    value[src + n] = value[src] * 10 + 1000;
  }

  let checksum = 0n;
  const edits = [[0, 0], [2 * n, 17], [3 * n, 1050], [scale, 5], [offset, 2000]];
  for (const [edit, target] of edits) {
    const plan = redirect(owner, edit);
    const stay = plan.length ? plan[plan.length - 1] : edit;
    if (edit >= scale) {
      for (let i = 2 * n + 1; i <= 3 * n; i++) plan.push(i);
    } else if (edit > n && edit <= 2 * n) {
      plan.push(edit + n);
    }
    for (let step = 0; step < (edit === 0 ? 100 : 10); step++) {
      value[edit] = edit === 0 ? step : target;
      for (const dst of plan) {
        let x = value[owner[dst]];
        if (dst > 2 * n) x = x * value[scale] + value[offset];
        else if (dst > n) x = Math.trunc((x - value[offset]) / value[scale]);
        value[dst] = x;
        checksum += BigInt(x);
      }
    }
    redirect(owner, stay);
  }
  return [checksum.toString(), value[n], value[2 * n], value[3 * n]].join(" ") + "\n";
}

const arg = process.argv[2];
const n = arg !== undefined && arg !== "" ? Number(arg) : 50;
if (!Number.isInteger(n) || n < 1) process.exit(1);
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
