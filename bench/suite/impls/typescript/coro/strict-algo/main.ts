import { argument, run } from "./runner.ts";

function* integers() {
  for (let n = 2; ; n++) yield n;
}

function* filter(source: Generator<number>, prime: number): Generator<number> {
  for (const value of source) {
    if (value % prime !== 0) yield value;
  }
}

function solve(n: number): string {
  let source: Generator<number> = integers();
  let output = "";
  for (let i = 0; i < n; i++) {
    const prime: number = source.next().value;
    output += prime + "\n";
    source = filter(source, prime);
  }
  return output;
}

run(solve, argument(100));
