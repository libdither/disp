import { argument, run } from "./runner.ts";

function solve(n: number): string {
  const prev = new Int32Array(512);
  const next = new Int32Array(512);
  const values = new Array<bigint | undefined>(512);
  let head = -1, tail = -1, size = 0;
  let hits = 0, misses = 0, evictions = 0;
  let state = 0x123456789abcdef0n;
  let checksum = 0xcbf29ce484222325n;

  function mix(value: bigint) {
    checksum = BigInt.asUintN(64, (checksum ^ value) * 1099511628211n);
  }

  function detach(k: number) {
    if (prev[k] < 0) head = next[k];
    else next[prev[k]] = next[k];
    if (next[k] < 0) tail = prev[k];
    else prev[next[k]] = prev[k];
  }

  for (let step = 0; step < n; step++) {
    state = BigInt.asUintN(64, state * 6364136223846793005n + 1442695040888963407n);
    const key = Number((state >> 16n) & 511n);
    const value = values[key];
    if ((state >> 32n) % 10n < 6n) {
      if (value === undefined) {
        misses++;
        mix(BigInt(key + 1));
        continue;
      }
      hits++;
      mix(value);
    } else {
      if (value === undefined) {
        if (size === 256) {
          values[tail] = undefined;
          detach(tail);
          evictions++;
        } else size++;
      }
      values[key] = ((state >> 8n) ^ BigInt(step)) & 0xffffffffn;
    }
    if (value !== undefined) detach(key);
    prev[key] = -1;
    next[key] = head;
    if (head < 0) tail = key;
    else prev[head] = key;
    head = key;
  }
  for (let k = head; k >= 0; k = next[k]) mix((BigInt(k) << 32n) | values[k]!);
  return `${hits} ${misses} ${evictions} ${size} ${checksum.toString(16).padStart(16, "0")}\n`;
}

run(solve, argument(2000));
