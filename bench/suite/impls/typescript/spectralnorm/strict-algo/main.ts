import { argument, run } from "./runner.ts";

function denominator(i: number, j: number): number {
  const sum = i + j;
  const product = sum * (sum + 1);
  if (Number.isSafeInteger(product)) return product / 2 + i + 1;
  const k = BigInt(sum);
  return Number(k * (k + 1n) / 2n + BigInt(i) + 1n);
}

function multiply(u: Float64Array, out: Float64Array, transpose: boolean) {
  for (let i = 0; i < u.length; i++) {
    let sum = 0;
    for (let j = 0; j < u.length; j++) {
      const d = transpose ? denominator(j, i) : denominator(i, j);
      sum += (1.0 / d) * u[j];
    }
    out[i] = sum;
  }
}

function solve(n: number) {
  const u = new Float64Array(n);
  const v = new Float64Array(n);
  const tmp = new Float64Array(n);
  u.fill(1.0);

  for (let i = 0; i < 10; i++) {
    multiply(u, tmp, false);
    multiply(tmp, v, true);
    multiply(v, tmp, false);
    multiply(tmp, u, true);
  }

  let vBv = 0.0;
  let vv = 0.0;
  for (let i = 0; i < n; i++) {
    const vi = v[i];
    vBv += u[i] * vi;
    vv += vi * vi;
  }
  return `${Math.sqrt(vBv / vv).toFixed(9)}\n`;
}

run(solve, argument(100));
