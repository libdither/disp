declare const process: {
  getBuiltinModule(name: "fs"): { readFileSync(fd: number): Uint8Array };
  env: { BENCH_ITERS?: string };
  stdout: { write(data: string | Uint8Array): void };
  stderr: { write(data: string): void };
  hrtime: { bigint(): bigint };
};

function solve(data: Uint8Array) {
  const out: number[] = [], bases: number[] = [];
  function flush() {
    let col = 0;
    while (bases.length) {
      out.push(bases.pop()!);
      if (++col % 60 === 0 || !bases.length) out.push(10);
    }
  }
  let header = false, line = true;
  for (const [j, c] of data.entries()) {
    if (line && c === 62) {
      flush();
      header = true;
    }
    line = c === 10 || c === 13;
    if (header) out.push(c);
    else if (!line) {
      const i = "ABCDGHKMNRSTUVWY".indexOf(String.fromCharCode(c & 223));
      bases.push(i < 0 ? c : "TVGHCDMKNYSAABWR".charCodeAt(i));
    }
    if (line) header = header && c === 13 && data[j+1] === 10;
  }
  flush();
  return Uint8Array.from(out);
}

const input = process.getBuiltinModule("fs").readFileSync(0);
const runs = Number(process.env.BENCH_ITERS) || 0;
let output, iteration = 0;
do {
  const start = process.hrtime.bigint();
  output = solve(input);
  if (runs) process.stderr.write(`ITER_NS ${process.hrtime.bigint() - start}\n`);
} while (++iteration < runs);
process.stdout.write(output);
