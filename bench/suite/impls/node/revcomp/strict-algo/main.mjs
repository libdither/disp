const COMP = new Uint8Array(256);
for (let i = 0; i < 256; i++) {
  COMP[i] = i;
}
const FROM = "ABCDGHKMNRSTUVWYabcdghkmnrstuvwy";
const TO = "TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR";
for (let i = 0; i < FROM.length; i++) {
  COMP[FROM.charCodeAt(i)] = TO.charCodeAt(i);
}

function flushRevComp(input, start, end, out, outPos) {
  let col = 0;
  for (let j = end - 1; j >= start; j--) {
    const b = input[j];
    if (b === 10 || b === 13) continue;
    out[outPos++] = COMP[b];
    col++;
    if (col === 60) {
      out[outPos++] = 10;
      col = 0;
    }
  }
  if (col > 0) {
    out[outPos++] = 10;
  }
  return outPos;
}

function solve(input) {
  const len = input.length;
  if (len === 0) return Buffer.alloc(0);

  const out = Buffer.allocUnsafe(len + Math.ceil(len / 60) + 16);
  let outPos = 0;
  let bodyStart = 0;
  let searchPos = 0;

  while (searchPos < len) {
    const idx = input.indexOf(62, searchPos);
    if (idx === -1) break;
    if (idx > 0 && input[idx - 1] !== 10 && input[idx - 1] !== 13) {
      searchPos = idx + 1;
      continue;
    }
    if (idx > bodyStart) {
      outPos = flushRevComp(input, bodyStart, idx, out, outPos);
    }
    let hEnd = input.indexOf(10, idx + 1);
    if (hEnd === -1) {
      const cr = input.indexOf(13, idx + 1);
      hEnd = cr === -1 ? len : cr + 1;
    } else {
      hEnd += 1;
    }
    input.copy(out, outPos, idx, hEnd);
    outPos += hEnd - idx;
    bodyStart = hEnd;
    searchPos = hEnd;
  }

  if (bodyStart < len) {
    outPos = flushRevComp(input, bodyStart, len, out, outPos);
  }
  return out.subarray(0, outPos);
}

const input = globalThis.std
  ? new Buffer(std.in.readAsArrayBuffer())
  : (await import("node:fs")).readFileSync(0);
const rawIters = process.env.BENCH_ITERS;
const iters = rawIters ? parseInt(rawIters, 10) : 0;
if (Number.isInteger(iters) && iters > 0) {
  let out;
  for (let i = 0; i < iters; i++) {
    const t0 = process.hrtime.bigint();
    out = solve(input);
    const dt = process.hrtime.bigint() - t0;
    process.stderr.write(`ITER_NS ${dt}\n`);
  }
  process.stdout.write(out);
} else {
  process.stdout.write(solve(input));
}
