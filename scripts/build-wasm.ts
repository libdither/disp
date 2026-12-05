#!/usr/bin/env tsx
// Standalone Disp -> WebAssembly compiler CLI (`npm run build:wasm`):
//   Compiles any eligible first-order Disp definition(s) via Phase F0a (`auto-compile.ts`)
//   to native `WTModule` and emits real `.wasm` binary bytes via `wasmEmitBytes` (or prints
//   the compiled module summary / writes into `RefinementStore`).
//
// Usage:
//   npm run build:wasm -- <file.disp> [--fn=<name>] [--out=<file.wasm>] [--raw] [--store=<dir>]

import { writeFileSync } from "node:fs"
import { resolve } from "node:path"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { RefinementStore, hashTreeHandle } from "../src/opt/store.js"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"

const args = process.argv.slice(2)
const hasFlag = (f: string) => args.includes(f)
const valOf = (name: string) => {
  const pref = `--${name}=`
  return args.find(a => a.startsWith(pref))?.slice(pref.length)
}

if (hasFlag("--help") || hasFlag("-h") || args.length === 0) {
  console.log("usage: npm run build:wasm -- <file.disp> [--fn=<name>] [--out=<file.wasm>] [--raw] [--store=<dir>]")
  process.exit(0)
}

if (!wasmEvalAvailable()) {
  console.error("build:wasm requires evaluators/wasm-eval/artifacts/wasm_eval.node (run evaluators/wasm-eval/build-native.sh)")
  process.exit(1)
}

const file = args.find(a => !a.startsWith("-"))
if (!file) {
  console.error("build:wasm: missing <file.disp>")
  process.exit(1)
}

const fnName = valOf("fn")
const outPath = valOf("out")
const storeDir = valOf("store")
const raw = hasFlag("--raw")

const session = wasmEvalBackend.createSession()
const t0 = performance.now()
const filterNames = fnName ? new Set([fnName]) : undefined
const { compiled, skipped } = autoCompileDispFiles(session, [file], { raw, filterNames })
const compileMs = performance.now() - t0

if (compiled.length === 0) {
  console.error(`[build:wasm] no eligible functions compiled from ${file} (skipped: ${skipped.join(", ")})`)
  process.exit(1)
}

const store = storeDir ? new RefinementStore(storeDir) : null
const hashMemo = new Map<number, string>()

console.log(`[build:wasm] compiled ${compiled.length} function(s) from ${file} in ${compileMs.toFixed(0)}ms (skipped=${skipped.length})`)
for (const def of compiled) {
  const bytes = session.wasmEmitBytes(def.progHandle)
  const byteNote = bytes ? `${bytes.length} bytes` : "tree-host-abi"
  console.log(`  - ${def.name.padEnd(22)} arity=${def.arity} fns=${def.foModule.fns.length} ops=${String(def.ops).padStart(4)} wasm=${byteNote}`)
  if (outPath && (!fnName || def.name === fnName) && bytes) {
    writeFileSync(resolve(outPath), bytes)
    console.log(`[build:wasm] wrote ${bytes.length} bytes to ${outPath}`)
  }
  if (store) {
    const specHash = hashTreeHandle(session, def.handle, hashMemo)
    store.put({
      specName: def.name,
      specHash,
      tier: 2,
      target: "wasm-0",
      arity: def.arity,
      code: def.wasmModule,
      proof: { kind: "bounded-exhaustive", certName: "F0a.build_wasm" },
      metrics: {
        wasmOps: def.ops,
        instrCount: def.ops,
        wasmBytes: bytes?.length,
        jitNs: Math.max(10, def.ops * 4),
      },
      wasmBytesB64: bytes ? Buffer.from(bytes).toString("base64") : undefined,
    })
  }
}
