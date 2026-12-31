import { argument, run } from "./runner.ts";

function solve(n: number) {
  const header = new TextEncoder().encode(`P4\n${n} ${n}\n`);
  const rowBytes = Math.ceil(n / 8);
  const out = new Uint8Array(header.length + n * rowBytes);
  out.set(header);

  const invN = 2.0 / n;
  const crTable = new Float64Array(n);
  for (let x = 0; x < n; x++) {
    crTable[x] = x * invN - 1.5;
  }

  let pos = header.length;
  for (let y = 0; y < n; y++) {
    const ci = y * invN - 1.0;
    let byteAcc = 0;
    let bitNum = 0;
    for (let x = 0; x < n; x++) {
      const cr = crTable[x];
      let zr = cr;
      let zi = ci;
      let bit = 1;
      for (let iter = 0; iter < 49; iter++) {
        const tr = zr * zr;
        const ti = zi * zi;
        if (tr + ti > 4.0) {
          bit = 0;
          break;
        }
        zi = (zr + zr) * zi + ci;
        zr = tr - ti + cr;
      }
      if (bit === 1 && zr * zr + zi * zi > 4.0) {
        bit = 0;
      }
      byteAcc = (byteAcc << 1) | bit;
      bitNum++;
      if (bitNum === 8) {
        out[pos++] = byteAcc;
        byteAcc = 0;
        bitNum = 0;
      }
    }
    if (bitNum > 0) {
      out[pos++] = byteAcc << (8 - bitNum);
    }
  }
  return out;
}

run(solve, argument(200));
