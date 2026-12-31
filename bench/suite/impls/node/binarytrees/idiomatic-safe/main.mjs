function buildTree(depth) {
  return depth > 0
    ? { left: buildTree(depth - 1), right: buildTree(depth - 1) }
    : { left: null, right: null };
}

function countNodes(node) {
  return node.left === null ? 1 : 1 + countNodes(node.left) + countNodes(node.right);
}

function solve(n) {
  const minDepth = 4;
  const maxDepth = Math.max(minDepth + 2, n);
  const stretchDepth = maxDepth + 1;

  const out = [`stretch tree of depth ${stretchDepth}\t check: ${countNodes(buildTree(stretchDepth))}`];
  const longLived = buildTree(maxDepth);

  for (let depth = minDepth; depth <= maxDepth; depth += 2) {
    const iterations = 2 ** (maxDepth - depth + minDepth);
    let total = 0;
    for (let i = 0; i < iterations; i++) {
      total += countNodes(buildTree(depth));
    }
    out.push(`${iterations}\t trees of depth ${depth}\t check: ${total}`);
  }

  out.push(`long lived tree of depth ${maxDepth}\t check: ${countNodes(longLived)}`);
  return `${out.join("\n")}\n`;
}

const rawArg = process.argv[2]?.trim();
const parsed = rawArg ? Number.parseInt(rawArg, 10) : 10;
const n = Number.isInteger(parsed) ? parsed : 10;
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
