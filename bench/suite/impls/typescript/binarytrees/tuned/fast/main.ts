declare const process: {
  argv: string[];
  env: { BENCH_ITERS?: string };
  stdout: { write(data: string | Uint8Array): void };
  stderr: { write(data: string): void };
  hrtime: { bigint(): bigint };
};

function solve(n: number) {
  n = Math.max(6, n);
  // A breadth-first pool stores the first of each pair of siblings.
  const pool = new Uint32Array(2 ** (n+2));
  function build(depth: number, nodes = pool) {
    const leaves = 2 ** depth;
    for (let i = 1; i < leaves; i++) nodes[i] = i+i;
    nodes.fill(0, leaves, 2*leaves);
    return nodes;
  }
  function check(nodes: Uint32Array, root = 1): number {
    const left = nodes[root];
    return left ? 1 + check(nodes, left) + check(nodes, left+1) : 1;
  }

  let out = `stretch tree of depth ${n+1}\t check: ${check(build(n+1))}\n`;
  const tree = build(n, new Uint32Array(2 ** (n+1)));
  for (let d = 4; d <= n; d += 2) {
    const count = 2 ** (n-d+4);
    let sum = 0;
    for (let i = 0; i < count; i++) sum += check(build(d));
    out += `${count}\t trees of depth ${d}\t check: ${sum}\n`;
  }
  return out + `long lived tree of depth ${n}\t check: ${check(tree)}\n`;
}

const input = Number(process.argv[2]?.trim() || 10);
const runs = Number(process.env.BENCH_ITERS) || 0;
let output, iteration = 0;
do {
  const start = process.hrtime.bigint();
  output = solve(input);
  if (runs) process.stderr.write(`ITER_NS ${process.hrtime.bigint() - start}\n`);
} while (++iteration < runs);
process.stdout.write(output);
