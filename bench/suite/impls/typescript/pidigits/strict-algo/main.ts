import { argument, run } from "./runner.ts";

function solve(n: number) {
  let acc = 0n;
  let den = 1n;
  let num = 1n;
  let k = 0n;
  let i = 0;
  let col = 0;
  let line = "";
  const out = [];

  while (i < n) {
    k += 1n;
    const k2 = (k << 1n) + 1n;
    acc += num << 1n;
    acc *= k2;
    den *= k2;
    num *= k;
    if (num > acc) continue;

    const tmp = num * 3n + acc;
    const d3 = tmp / den;
    const d4 = (tmp + num) / den;
    if (d3 !== d4) continue;

    line += String(d3);
    i++;
    col++;
    if (col === 10) {
      out.push(`${line}\t:${i}\n`);
      line = "";
      col = 0;
    }

    acc -= den * d3;
    acc *= 10n;
    num *= 10n;
  }

  if (col > 0) {
    out.push(`${line.padEnd(10, " ")}\t:${i}\n`);
  }
  return out.join("");
}

run(solve, argument(30));
