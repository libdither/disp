import { defineConfig, configDefaults } from "vitest/config";

// Cap parallel test workers so multi-GB Rust arenas across heavy test files
// (disp.test.ts, std_traits.test.ts, guards.test.ts, modules.test.ts) don't
// stampede host RAM on high-core machines. Override via VITEST_MAX_WORKERS.
const envWorkers = Number(process.env.VITEST_MAX_WORKERS);
const maxWorkers = Number.isFinite(envWorkers) && envWorkers > 0 ? envWorkers : 4;

const extraExclude = (process.env.VITEST_EXCLUDE ?? "")
  .split(",")
  .map(s => s.trim())
  .filter(Boolean);

export default defineConfig({
  test: {
    exclude: [...configDefaults.exclude, "**/.claude/**", "**/archive/**", ...extraExclude],
    poolOptions: {
      threads: { minThreads: 1, maxThreads: maxWorkers },
      forks: { minForks: 1, maxForks: maxWorkers },
    },
    // NOTE: the heap bump for the strict universe (Type := StrictType) lives in the
    // package.json "test" script as NODE_OPTIONS=--max-old-space-size=8192 — it propagates
    // to the worker processes, whereas poolOptions.execArgv did not take effect here.
    // disp.test.ts loads the kernel ~29x per worker; the strict check retains ~3-4x more
    // per load than the old lean Type (4GB OOMs; 8GB ok). Real programs load the kernel once.
  },
});
