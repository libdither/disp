#!/usr/bin/env tsx
// Disp Proof Tactic CLI (`npm run prove`):
//   1. Prove a standalone Disp equality goal directly from the command line:
//        npm run prove -- --goal='{xs : List(Tree), f : Tree -> Tree} -> Eq(length(map(append(xs, []), f)), length(xs))'
//   2. Scan a `.disp` file for `:= auto` equality theorem holes, auto-discover already-proved
//      `Eq(...)` lemmas from the file and its imports, synthesize kernel-checked proofs under
//      `strictKernel: true`, and optionally splice them in with `--write`:
//        npm run prove -- path/to/file.disp [--write] [--t0]

import { readFileSync, writeFileSync } from "node:fs"
import { resolve } from "node:path"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import {
  createCachedTacticRunner,
  discoverModuleEqLemmas,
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
const extraLemmas = discoverModuleEqLemmas([absPath, ...importFiles])
const lines = src.split(/\r?\n/)
let holes = 0
let solved = 0
const outLines = [...lines]

for (let i = 0; i < lines.length; i++) {
  const line = lines[i]
  const m = /^(\s*(?:export\s+)?(?:let\s+)?([A-Za-z_][A-Za-z0-9_]*)\s*:\s*(\{[\s\S]+?Eq\([\s\S]+?\))\s*:=\s*)auto\s*$/.exec(line)
  if (!m) continue
  holes++
  const [, prefix, name, sig] = m
  const goal = parseDispEqGoal(sig, name)
  const res = runner.prove(goal, {
    extraLemmas,
    extraImports: importFiles,
    mode,
  })
  printResult(res)
  if (res.proved) {
    solved++
    if (writeBack) {
      const indent = /^(\s*)/.exec(line)?.[1] ?? ""
      const proofLines = res.synthesizedDispProof.split("\n")
      if (proofLines.length === 1) {
        outLines[i] = `${prefix}${proofLines[0]}`
      } else {
        const defs = proofLines.slice(0, -1).map(l => `${indent}\t${l}`).join("\n")
        const term = proofLines[proofLines.length - 1]
        outLines[i] = `${prefix}{\n${defs}\n${indent}\t${term}\n${indent}}`
      }
    }
  }
}

if (holes === 0) {
  console.log(`[prove] no ':= auto' equality holes found in ${targetFile} (discovered ${extraLemmas.length} module lemma(s))`)
} else {
  console.log(`[prove] solved ${solved}/${holes} hole(s) in ${targetFile} (discovered ${extraLemmas.length} module lemma(s))`)
  if (writeBack && solved > 0) {
    writeFileSync(absPath, outLines.join("\n"))
    console.log(`[prove] wrote verified proofs into ${targetFile}`)
  }
}
process.exit(solved === holes ? 0 : 1)
