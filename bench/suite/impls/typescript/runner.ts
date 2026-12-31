declare const process: {
  argv: string[];
  env: { BENCH_ITERS?: string };
  getBuiltinModule(name: "fs"): { readFileSync(fd: number): Uint8Array };
  hrtime: { bigint(): bigint };
  stdout: { write(data: string | Uint8Array): void };
  stderr: { write(data: string): void };
};

export function argument(fallback: number): number {
  return Number(process.argv[2]?.trim() || fallback);
}

export function stdin(): Uint8Array {
  return process.getBuiltinModule("fs").readFileSync(0);
}

export function run<T>(solve: (input: T) => string | Uint8Array, input: T): void {
  const iters = Number(process.env.BENCH_ITERS);
  if (!(iters > 0)) {
    process.stdout.write(solve(input));
    return;
  }
  let output: string | Uint8Array = "";
  for (let i = 0; i < iters; i++) {
    const start = process.hrtime.bigint();
    output = solve(input);
    const elapsed = process.hrtime.bigint() - start;
    process.stderr.write(`ITER_NS ${elapsed}\n`);
  }
  process.stdout.write(output);
}
