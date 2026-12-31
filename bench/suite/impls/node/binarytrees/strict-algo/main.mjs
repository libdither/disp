class TreeNode {
  constructor(left, right) {
    this.left = left;
    this.right = right;
  }
}

function makeTree(depth) {
  if (depth <= 0) {
    return new TreeNode(null, null);
  }
  const next = depth - 1;
  return new TreeNode(makeTree(next), makeTree(next));
}

function checkTree(node) {
  if (node.left === null) {
    return 1;
  }
  return 1 + checkTree(node.left) + checkTree(node.right);
}

function solve(n) {
  const minDepth = 4;
  const maxDepth = Math.max(minDepth + 2, n);
  const stretchDepth = maxDepth + 1;

  const lines = [];
  const stretchCheck = checkTree(makeTree(stretchDepth));
  lines.push(`stretch tree of depth ${stretchDepth}\t check: ${stretchCheck}`);

  const longLivedTree = makeTree(maxDepth);

  for (let depth = minDepth; depth <= maxDepth; depth += 2) {
    const iterations = 2 ** (maxDepth - depth + minDepth);
    let check = 0;
    for (let i = 0; i < iterations; i++) {
      check += checkTree(makeTree(depth));
    }
    lines.push(`${iterations}\t trees of depth ${depth}\t check: ${check}`);
  }

  lines.push(`long lived tree of depth ${maxDepth}\t check: ${checkTree(longLivedTree)}`);
  return lines.join("\n") + "\n";
}

const rawArg = process.argv[2]?.trim();
const parsed = rawArg ? parseInt(rawArg, 10) : 10;
const n = Number.isInteger(parsed) ? parsed : 10;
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
