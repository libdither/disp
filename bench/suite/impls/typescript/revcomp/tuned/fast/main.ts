declare const process: {
  getBuiltinModule(name: "fs"): { readFileSync(fd: number): Uint8Array };
  env: { BENCH_ITERS?: string };
  stdout: { write(data: string | Uint8Array): void };
  stderr: { write(data: string): void };
  hrtime: { bigint(): bigint };
};

function solve(data: Uint8Array) {
  const table = Uint16Array.from({ length: 256 }, (_, i) => i);
  for (let i = 0; i < 16; i++) {
    const c = "ABCDGHKMNRSTUVWY".charCodeAt(i);
    table[c] = table[c+32] = "TVGHCDMKNYSAABWR".charCodeAt(i);
  }
  table[10] = table[13] = 256;
  const out = new Uint8Array(data.length + Math.ceil(data.length/60) + 1);
  let pos = 0, start = 0;
  for (let i = 0; ; ) {
    let end = data.indexOf(62, i);
    while (end > 0 && data[end-1] !== 10 && data[end-1] !== 13) {
      end = data.indexOf(62, end+1);
    }
    if (end < 0) end = data.length;
    let col = 0, j = end;
    while (j > start) {
      // A high bit in the lookup result flags a line break anywhere in the group.
      if (j-start >= 4 && col <= 56) {
        const a = table[data[j-1]], b = table[data[j-2]];
        const c = table[data[j-3]], d = table[data[j-4]];
        if ((a | b | c | d) < 256) {
          out[pos++] = a;
          out[pos++] = b;
          out[pos++] = c;
          out[pos++] = d;
          j -= 4;
          col += 4;
          if (col < 60) continue;
        }
      }
      if (col < 60) {
        const base = table[data[--j]];
        if (base === 256) continue;
        out[pos++] = base;
        if (++col < 60) continue;
      }
      out[pos++] = 10;
      col = 0;
    }
    if (col) out[pos++] = 10;
    if (end === data.length) break;
    start = end;
    while (start < data.length && data[start] !== 10 && data[start] !== 13) start++;
    if (data[start] === 13) start++;
    if (data[start] === 10) start++;
    out.set(data.subarray(end, start), pos);
    pos += start-end;
    i = start;
  }
  return out.subarray(0, pos);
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
