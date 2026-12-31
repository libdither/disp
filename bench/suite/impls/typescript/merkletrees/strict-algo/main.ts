import { argument, run } from "./runner.ts";

type Tree = { hash: bigint; left: Tree; right: Tree } | { hash: bigint; left: null; right: null };

function mix(x: bigint): bigint {
  x = BigInt.asUintN(64, (x ^ (x >> 30n)) * 0xbf58476d1ce4e5b9n);
  x = BigInt.asUintN(64, (x ^ (x >> 27n)) * 0x94d049bb133111ebn);
  return x ^ (x >> 31n);
}

function combine(left: bigint, right: bigint): bigint {
  const rot = BigInt.asUintN(64, (right << 17n) | (right >> 47n));
  return mix(left ^ rot ^ 0xd1b54a32d192ed03n);
}

function build(depth: number, index: bigint): Tree {
  if (!depth) return { hash: mix(index ^ 0x9e3779b97f4a7c15n), left: null, right: null };
  const left = build(depth - 1, index << 1n);
  const right = build(depth - 1, (index << 1n) | 1n);
  return { hash: combine(left.hash, right.hash), left, right };
}

function verify(tree: Tree): number {
  if (!tree.left) return 1;
  const l = verify(tree.left);
  const r = verify(tree.right);
  if (!l || !r || tree.hash !== combine(tree.left.hash, tree.right.hash)) return 0;
  return 1 + l + r;
}

function solve(depth: number): string {
  const root = build(depth, 0n);
  return `${root.hash.toString(16).padStart(16, "0")} ${verify(root)}\n`;
}

run(solve, argument(10));
