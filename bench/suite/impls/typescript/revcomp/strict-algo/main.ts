import { run, stdin } from "./runner.ts";

const complement = Uint8Array.from({ length: 256 }, (_, i) => i);
for (let i = 0; i < 16; i++) {
  const c = "ABCDGHKMNRSTUVWY".charCodeAt(i);
  complement[c] = complement[c + 32] = "TVGHCDMKNYSAABWR".charCodeAt(i);
}

function solve(input: Uint8Array): Uint8Array {
  const output = new Uint8Array(input.length + Math.ceil(input.length / 60) + 1);
  let pos = 0, start = 0;
  function flush(end: number) {
    let col = 0;
    for (let j = end - 1; j >= start; j--) {
      const c = input[j];
      if (c === 10 || c === 13) continue;
      output[pos++] = complement[c];
      if (++col === 60) {
        output[pos++] = 10;
        col = 0;
      }
    }
    if (col) output[pos++] = 10;
  }
  for (let i = 0; i < input.length;) {
    const line = i;
    while (i < input.length && input[i] !== 10 && input[i] !== 13) i++;
    if (input[i] === 13) i++;
    if (input[i] === 10) i++;
    if (input[line] === 62) {
      flush(line);
      output.set(input.subarray(line, i), pos);
      pos += i - line;
      start = i;
    }
  }
  flush(input.length);
  return output.subarray(0, pos);
}

run(solve, stdin());
