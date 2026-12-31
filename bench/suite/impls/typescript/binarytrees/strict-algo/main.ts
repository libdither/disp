import { argument, run } from "./runner.ts";

class TreeNode {
  constructor(readonly left: TreeNode | null, readonly right: TreeNode | null) {}
}

function makeTree(depth: number): TreeNode {
  if (depth <= 0) {
    return new TreeNode(null, null);
  }
  const next = depth - 1;
  return new TreeNode(makeTree(next), makeTree(next));
}

function checkTree(node: TreeNode): bigint {
  if (node.left === null || node.right === null) {
    return 1n;
  }
  return 1n + checkTree(node.left) + checkTree(node.right);
}

function solve(n: number) {
  const minDepth = 4;
  const maxDepth = Math.max(minDepth + 2, n);
  const stretchDepth = maxDepth + 1;

  const lines = [];
  const stretchCheck = checkTree(makeTree(stretchDepth));
  lines.push(`stretch tree of depth ${stretchDepth}\t check: ${stretchCheck}`);

  const longLivedTree = makeTree(maxDepth);

  for (let depth = minDepth; depth <= maxDepth; depth += 2) {
    const iterations = 1n << BigInt(maxDepth - depth + minDepth);
    let check = 0n;
    for (let i = 0n; i < iterations; i++) {
      check += checkTree(makeTree(depth));
    }
    lines.push(`${iterations}\t trees of depth ${depth}\t check: ${check}`);
  }

  lines.push(`long lived tree of depth ${maxDepth}\t check: ${checkTree(longLivedTree)}`);
  return lines.join("\n") + "\n";
}

run(solve, argument(10));
