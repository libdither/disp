#!/usr/bin/env tsx
// Disp Proof Tactic CLI (`npm run prove`):
//   1. Prove a standalone Disp equality goal directly from the command line:
//        npm run prove -- --goal='{xs : List(Tree), f : Tree -> Tree} -> Eq(length(map(append(xs, []), f)), length(xs))'
//   2. Parse a `.disp` file with Disp's real parser (`parseItems`) for `:= auto` equality holes,
//      auto-discover already-proved `Eq(...)` lemmas from the file and its imports, synthesize
//      clean 1-line proofs citing `lib/search/laws.disp` under `strictKernel: true`, and optionally
//      splice them in with `--write`:
//        npm run prove -- path/to/file.disp [--write] [--t0]

import { readFileSync, writeFileSync } from "node:fs"
import { relative, dirname, resolve } from "node:path"
import { parseItems } from "../src/parse.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import {
  LAWS_MODULE_PATH,
  createCachedTacticRunner,
  discoverModuleEqLemmas,
  exprToProofGoal,
  parseDispEqGoal,
  type AutoProofResult,
} from "../evaluators/wasm-eval/flywheel/proof-tactic.js"

const args = process.argv.slice(2)
const hasFlag = (f: string) => args.includes(f)
const valOf = (name: string) => {
  const pref = `--${name}=`
  return args.find(a => a.startsWith(pref))?.slice(pref.length)
}
const valsOf = (name: string) => {
  const pref = `--${name}=`
  return args.filter(a => a.startsWith(pref)).map(a => a.slice(pref.length))
}

if (hasFlag("--help") || hasFlag("-h") || args.length === 0) {
  console.log("usage:")
  console.log("  npm run prove -- --goal='<Disp Eq signature>' [--import=<file.disp>] [--t0]")
  console.log("  npm run prove -- <file.disp> [--write] [--t0]")
  process.exit(0)
}

if (!wasmEvalAvailable()) {
  console.error("prove requires evaluators/wasm-eval/artifacts/wasm_eval.node (run evaluators/wasm-eval/build-native.sh)")
  process.exit(1)
}

const mode: "t1" | "t0" = hasFlag("--t0") ? "t0" : "t1"
const goalArg = valOf("goal")
const importFiles = valsOf("import")
const writeBack = hasFlag("--write")
const targetFile = args.find(a => !a.startsWith("-"))

const session = wasmEvalBackend.createSession({ strictKernel: true })
const runner = createCachedTacticRunner(session)

function printResult(r: AutoProofResult): void {
  const status = r.proved && r.kernelVerified ? "PROVED" : "FAILED"
  console.log(
    `[prove] ${status} ${r.name} via ${r.strategy} (${r.ms.toFixed(0)}ms` +
    `${r.lemmasUsed.length > 0 ? `, lemmas=[${r.lemmasUsed.join(", ")}]` : ""})`,
  )
  if (r.proved) {
    console.log("--- synthesized proof ---")
    console.log(r.synthesizedDispProof)
  }
}

if (goalArg) {
  const extraLemmas = importFiles.length > 0 ? discoverModuleEqLemmas(importFiles) : []
  const goal = parseDispEqGoal(goalArg, "cli_goal")
  const res = runner.prove(goal, {
    extraLemmas,
    extraImports: importFiles,
    mode,
  })
  printResult(res)
  process.exit(res.proved ? 0 : 1)
}

if (!targetFile) {
  console.error("prove: pass either --goal='...' or <file.disp>")
  process.exit(1)
}

const absPath = resolve(targetFile)
const src = readFileSync(absPath, "utf-8")
const items = parseItems(src, absPath)
const extraLemmas = discoverModuleEqLemmas([absPath, ...importFiles])
const lines = src.split(/\r?\n/)
let holes = 0
let solved = 0
let needsLawsImport = false
const outLines = [...lines]

const hasLawsImport = items.some(
  it => it.tag === "open" && it.expr.tag === "use" && resolve(dirname(absPath), it.expr.path) === resolve(LAWS_MODULE_PATH),
)

for (const item of items) {
  if (item.tag !== "field" || !item.type || !item.value) continue
  if (item.value.tag !== "var" || item.value.name !== "auto") continue
  let goal
  try {
    goal = exprToProofGoal(item.type, item.name)
  } catch {
    continue
  }
  holes++
  const res = runner.prove(goal, {
    extraLemmas,
    extraImports: importFiles,
    mode,
  })
  printResult(res)
  if (res.proved) {
    solved++
    if (res.usesLawsModule) needsLawsImport = true
    if (writeBack && item.endLine != null) {
      const idx = item.endLine - 1
      outLines[idx] = outLines[idx].replace(/(:=\s*)auto\s*$/, `$1${res.synthesizedDispProof}`)
    }
  }
}

if (holes === 0) {
  console.log(`[prove] no ':= auto' equality holes found in ${targetFile} (discovered ${extraLemmas.length} module lemma(s))`)
} else {
  console.log(`[prove] solved ${solved}/${holes} hole(s) in ${targetFile} (discovered ${extraLemmas.length} module lemma(s))`)
  if (writeBack && solved > 0) {
    if (needsLawsImport && !hasLawsImport) {
      const rel = relative(dirname(absPath), resolve(LAWS_MODULE_PATH)).replace(/\\/g, "/")
      outLines.unshift(`open use "${rel}"`)
    }
    writeFileSync(absPath, outLines.join("\n"))
    console.log(`[prove] wrote verified 1-line proofs into ${targetFile}`)
  }
}
process.exit(solved === holes ? 0 : 1)
