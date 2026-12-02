// Layer 3 (Neural / LLM): Pluggable LlmBackend + ClaudeCliBackend (`fable` & `opus`),
// RecordingLlmBackend (persists live responses in `llm-cache.json`), and ReplayLlmBackend
// (100% deterministic offline backend for vitest CI).

import { spawn } from "node:child_process"
import { createHash } from "node:crypto"
import { existsSync, readFileSync, writeFileSync } from "node:fs"
import { BIN_OPS, TREE_OPS, type BinOp, type TreeOp, type WFunc, type WInstr } from "./ast.js"
import type { CandidateRule, DispProofSpec } from "./distill.js"

export type ClaudeModel = "fable" | "opus"

export interface LlmRequest {
  model: ClaudeModel
  effort?: "low" | "medium" | "high"
  target: string
  arity: number
  isTree: boolean
  dispSource: string
  typeSig?: string
  baselineSummary: string
  autoDocDigest: string
  failures: string[]
  round: number
}

export interface LlmResponse {
  model: ClaudeModel
  reasoning: string
  summary: string
  program: WFunc | null
  proofSketch?: string
  dispProof?: DispProofSpec
  candidateRules: CandidateRule[]
  ms: number
  tokens: number
  cached?: boolean
  rawError?: string
}

export interface LlmBackend {
  readonly name: string
  propose(req: LlmRequest): Promise<LlmResponse>
}

// ---- Structured JSON schema & strict validator for WFunc / WTFunc

const RESPONSE_SCHEMA = JSON.stringify({
  type: "object",
  additionalProperties: false,
  required: ["reasoning", "summary", "program", "candidateRules"],
  properties: {
    reasoning: { type: "string" },
    summary: { type: "string", description: "One-line AutoDoc summary of the algorithm" },
    proofSketch: { type: "string" },
    dispProof: {
      type: "object",
      additionalProperties: false,
      required: ["specExpr", "proofTerm", "kind"],
      properties: {
        prelude: { type: "string" },
        specExpr: { type: "string" },
        proofTerm: { type: "string" },
        kind: { type: "string", enum: ["kernel-certified", "kernel-step-and-inductive"] },
      },
    },
    program: {
      type: "object",
      additionalProperties: false,
      required: ["isTree", "arity", "numLocals", "memWords", "body"],
      properties: {
        isTree: { type: "boolean" },
        arity: { type: "integer", minimum: 0, maximum: 8 },
        numLocals: { type: "integer", minimum: 0, maximum: 16 },
        memWords: { type: "integer", minimum: 0, maximum: 1024 },
        body: { type: "array", items: { type: "object" } },
      },
    },
    candidateRules: {
      type: "array",
      items: {
        type: "object",
        additionalProperties: false,
        required: ["name", "lhs", "rhs"],
        properties: {
          name: { type: "string" },
          lhs: { type: "string" },
          rhs: { type: "string" },
          doc: { type: "string" },
          domain: { type: "string", enum: ["u64", "tree", "mixed"] },
        },
      },
    },
  },
})

const BIN_SET = new Set<string>(BIN_OPS)
const TREE_SET = new Set<string>(TREE_OPS)

function parseInstr(raw: unknown): WInstr | null {
  if (!raw || typeof raw !== "object") return null
  const o = raw as Record<string, unknown>
  const op = String(o.op ?? "")
  if (op === "Const") {
    try {
      const v = BigInt.asUintN(64, BigInt(String(o.v ?? 0)))
      return { op: "Const", v }
    } catch { return null }
  }
  if (op === "LGet" || op === "LSet" || op === "LTee") {
    const i = Number(o.i)
    return Number.isInteger(i) && i >= 0 ? { op, i } : null
  }
  if (op === "Load" || op === "Store") {
    const off = Number(o.off ?? 0)
    return Number.isInteger(off) && off >= 0 ? { op, off } : null
  }
  if (op === "Br" || op === "BrIf") {
    const depth = Number(o.depth ?? 0)
    return Number.isInteger(depth) && depth >= 0 ? { op, depth } : null
  }
  if (op === "Block" || op === "Loop") {
    if (!Array.isArray(o.body)) return null
    const body = o.body.map(parseInstr)
    return body.every(Boolean) ? { op, body: body as WInstr[] } : null
  }
  if (op === "If") {
    if (!Array.isArray(o.then) || !Array.isArray(o.else)) return null
    const t = o.then.map(parseInstr), e = o.else.map(parseInstr)
    return t.every(Boolean) && e.every(Boolean) ? { op: "If", then: t as WInstr[], else: e as WInstr[] } : null
  }
  if (op === "Drop" || op === "Ret" || op === "Trap") return { op }
  if (BIN_SET.has(op)) return { op: op as BinOp }
  if (TREE_SET.has(op)) return { op: op as TreeOp }
  return null
}

export function parseProgramJson(raw: unknown, expectedArity: number, expectedTree: boolean): WFunc | null {
  if (!raw || typeof raw !== "object") return null
  const o = raw as Record<string, unknown>
  const arity = Number(o.arity ?? expectedArity)
  const numLocals = Number(o.numLocals ?? 0)
  const memWords = Number(o.memWords ?? 0)
  const isTree = Boolean(o.isTree ?? expectedTree)
  if (!Number.isInteger(arity) || arity !== expectedArity) return null
  if (!Number.isInteger(numLocals) || numLocals < 0 || numLocals > 32) return null
  if (!Number.isInteger(memWords) || memWords < 0 || memWords > 1024) return null
  if (!Array.isArray(o.body) || o.body.length === 0) return null
  const body = o.body.map(parseInstr)
  if (!body.every(Boolean)) return null
  return { arity, numLocals, memWords, body: body as WInstr[], ...(isTree ? { isTree: true } : {}) }
}

// ---- Prompt builder

export function buildPrompt(req: LlmRequest): string {
  const kind = req.isTree ? "WTFunc (isTree: true, raw disp Tree handles)" : "WFunc (isTree: false, 64-bit unsigned U64 words)"
  const parts = [
    `You are optimizing a disp function into a fast, exact Wasm-0/1 ${kind} program.`,
    ``,
    `## Target`,
    `- Name: ${req.target}`,
    `- Arity: ${req.arity}${req.typeSig ? `\n- Type: ${req.typeSig}` : ""}`,
    `- Baseline: ${req.baselineSummary}`,
    `- Disp source:\n\`\`\`disp\n${req.dispSource.trim()}\n\`\`\``,
    ``,
    `## Wasm-0/1 ISA (strict JSON instruction objects)`,
    `- Word ops: {"op":"Const","v":"0"}, {"op":"Add"|"Sub"|"Mul"|"DivU"|"RemU"|"And"|"Or"|"Xor"|"Shl"|"ShrU"|"Eq"|"LtU"|"LeU"}`,
    `  Binary ops pop b (top) then a, push (a op b). Comparisons push U64 1 (true) or 0 (false).`,
    `- Locals & stack: {"op":"LGet"|"LSet"|"LTee","i":N}, {"op":"Drop"|"Ret"|"Trap"}.`,
    `  Locals 0..arity-1 hold arguments; locals arity..arity+numLocals-1 start at ${req.isTree ? "TLeaf (tree)" : "0 (u64)"}.`,
    `- Memory: {"op":"Load"|"Store","off":N} (Store pops val then addr; index = addr + off < memWords).`,
    `- Control: {"op":"Block","body":[...]}, {"op":"Loop","body":[...]}, {"op":"If","then":[...],"else":[...]}, {"op":"Br"|"BrIf","depth":N}.`,
    `  IMPORTANT: Br 0 inside Loop restarts the Loop. Br 1 inside If inside Loop restarts the Loop!`,
    `  To break out of a Loop, wrap in Block([Loop([... BrIf 1 ...])]).`,
    `- 8 Tree ops (for WTFunc):`,
    `  {"op":"TLeaf"} pushes leaf t.`,
    `  {"op":"TTag"} pops tree, pushes U64: 0=leaf, 1=stem, 2=fork.`,
    `  {"op":"TChild0"} pops tree: leaf->leaf, stem(c)->c, fork(l,_)->l.`,
    `  {"op":"TChild1"} pops tree: leaf->leaf, stem(_)->leaf, fork(_,r)->r.`,
    `  {"op":"TMkStem"} pops c, pushes stem(c).`,
    `  {"op":"TMkFork"} pops r (top) then l, pushes fork(l, r).`,
    `  {"op":"TEq"} pops b (top) then a, pushes U64 1 if equal else 0.`,
    `  {"op":"TApply"} pops x (top) then f, pushes f(x) (full disp tree-calculus reduction; unlocks higher-order combinators like map/filter/fold/any/all; push f FIRST, then x, then TApply).`,
    ``,
    `## Disp Data Encodings (EXACT)`,
    `- Bool: true = TLeaf (TTag==0), false = TMkStem(TLeaf) (TTag==1).`,
    `- Nat: 0 = TLeaf, succ(n) = TMkFork(TLeaf, n). (is_zero(x) <=> TTag(x)==0; pred(x) = TChild1(x)).`,
    `- List: [] = TLeaf, cons(h, tl) = TMkFork(h, tl). (is_nil(x) <=> TTag(x)==0; head = TChild0(x); tail = TChild1(x)).`,
    `- Pair(a, b) = TMkFork(a, b).`,
    `- Option: None = TMkFork("None", TLeaf), Some(v) = TMkFork("Some", v), where strings are lists of ASCII code-point Nats.`,
    `- Result: Ok(v) = TMkFork("Ok", v), Err(e) = TMkFork("Err", e). ("Ok" = [79, 107], "Err" = [69, 114, 114]).`,
    `- Higher-order combinators: when a parameter is a closure (e.g. f : A -> B or pred : A -> Bool), call it with [LGet(fIdx), <arg>, TApply]. For binary closures f : B -> A -> B, curry twice: [LGet(fIdx), <bArg>, TApply, <aArg>, TApply]. To test a Bool returned by pred(x): TTag == 0 means true (TLeaf).`,
    `- Static typing rule for Cranelift JIT: every local and every stack slot at If/Loop joins MUST keep one consistent type (U64 vs Tree).`,
    `  Do NOT store a U64 into a local that was read as a Tree, or vice versa. Keep stack height identical across If then/else branches.`,
    `  Function ends with the return value on top of stack.`,
  ]
  if (req.autoDocDigest.trim()) {
    parts.push(``, `## Existing Verified Knowledge`, req.autoDocDigest.trim())
  }
  if (req.failures.length > 0) {
    parts.push(``, `## Previous Failed Attempts (CEGIS — FIX THESE EXACT ISSUES!)`, ...req.failures.map(f => `- ${f}`))
  }
  parts.push(
    ``,
    `## Output`,
    `Return JSON matching the schema: a fast, exact program for ${req.target} (arity=${req.arity}, isTree=${req.isTree}),`,
    `a 1-line AutoDoc summary, an optional proofSketch, and 0-3 general s-expression rewrite rules in candidateRules`,
    `(egg syntax over num, add, sub, mul, div_u, rem_u, and, or, xor, shl, shr_u, eq, lt_u, le_u, if, tleaf, ttag, tchild0, tchild1, tmkstem, tmkfork, teq, tapply with pattern vars ?x, ?y).`,
  )
  return parts.join("\n")
}

// ---- Live Claude CLI Backend (`claude -p --model fable|opus`)

export class ClaudeCliBackend implements LlmBackend {
  readonly name = "claude-cli"
  readonly timeoutMs: number
  constructor(timeoutMs = 120_000) {
    this.timeoutMs = timeoutMs
  }

  async propose(req: LlmRequest): Promise<LlmResponse> {
    const prompt = buildPrompt(req)
    const args = [
      "-p",
      "--model", req.model,
      "--effort", req.effort ?? (req.model === "opus" ? "high" : "medium"),
      "--output-format", "json",
      "--json-schema", RESPONSE_SCHEMA,
      "--no-session-persistence",
      "--bare",
      "--tools", "",
    ]
    const t0 = performance.now()
    return new Promise<LlmResponse>(resolve => {
      const child = spawn("claude", args, { stdio: ["pipe", "pipe", "pipe"] })
      let stdout = "", stderr = "", killed = false
      const timer = setTimeout(() => {
        killed = true
        child.kill("SIGKILL")
      }, this.timeoutMs)
      child.stdout.on("data", d => { stdout += d.toString() })
      child.stderr.on("data", d => { stderr += d.toString() })
      child.on("error", err => {
        clearTimeout(timer)
        resolve({
          model: req.model, reasoning: "", summary: "", program: null, candidateRules: [],
          ms: performance.now() - t0, tokens: 0, rawError: `spawn error: ${err.message}`,
        })
      })
      child.on("close", code => {
        clearTimeout(timer)
        const ms = performance.now() - t0
        if (killed) {
          resolve({
            model: req.model, reasoning: "", summary: "", program: null, candidateRules: [],
            ms, tokens: 0, rawError: `claude CLI timed out after ${this.timeoutMs}ms`,
          })
          return
        }
        if (code !== 0) {
          resolve({
            model: req.model, reasoning: "", summary: "", program: null, candidateRules: [],
            ms, tokens: 0, rawError: `claude exit ${code}: ${(stderr || stdout).slice(0, 300)}`,
          })
          return
        }
        try {
          const jstart = stdout.indexOf("{")
          const env = JSON.parse(jstart >= 0 ? stdout.slice(jstart) : stdout) as Record<string, unknown>
          const usage = (env.usage ?? {}) as Record<string, number>
          const tokens = (usage.input_tokens ?? 0) + (usage.output_tokens ?? 0)
          const payload = (env.structured_output ?? (typeof env.result === "string" ? JSON.parse(env.result) : env.result)) as Record<string, unknown>
          const program = parseProgramJson(payload?.program, req.arity, req.isTree)
          const rulesRaw = Array.isArray(payload?.candidateRules) ? payload.candidateRules : []
          const candidateRules: CandidateRule[] = rulesRaw
            .filter((r): r is Record<string, unknown> => !!r && typeof r === "object" && typeof (r as Record<string, unknown>).lhs === "string" && typeof (r as Record<string, unknown>).rhs === "string")
            .map(r => ({
              name: String(r.name ?? "llm_rule"),
              lhs: String(r.lhs),
              rhs: String(r.rhs),
              doc: typeof r.doc === "string" ? r.doc : undefined,
              domain: r.domain === "u64" || r.domain === "tree" || r.domain === "mixed" ? r.domain : undefined,
            }))
          const dpRaw = payload?.dispProof as Record<string, unknown> | undefined
          const dispProof: DispProofSpec | undefined =
            dpRaw && typeof dpRaw.specExpr === "string" && typeof dpRaw.proofTerm === "string"
              ? {
                  prelude: typeof dpRaw.prelude === "string" ? dpRaw.prelude : undefined,
                  specExpr: dpRaw.specExpr,
                  proofTerm: dpRaw.proofTerm,
                  kind: dpRaw.kind === "kernel-certified" ? "kernel-certified" : "kernel-step-and-inductive",
                }
              : undefined
          resolve({
            model: req.model,
            reasoning: String(payload?.reasoning ?? ""),
            summary: String(payload?.summary ?? ""),
            proofSketch: typeof payload?.proofSketch === "string" ? payload.proofSketch : undefined,
            dispProof,
            program,
            candidateRules,
            ms,
            tokens,
            rawError: program ? undefined : "structured_output.program failed WInstr validation",
          })
        } catch (e) {
          resolve({
            model: req.model, reasoning: "", summary: "", program: null, candidateRules: [],
            ms, tokens: 0, rawError: `JSON parse failed: ${(e as Error).message} | raw=${stdout.slice(0, 200)}`,
          })
        }
      })
      child.stdin.write(prompt)
      child.stdin.end()
    })
  }
}

// ---- Recording / Caching Wrapper (`llm-cache.json`)

function requestKey(req: LlmRequest): string {
  const h = createHash("sha256")
  h.update(JSON.stringify([req.model, req.target, req.arity, req.isTree, req.round, req.failures]))
  return `${req.target}:${req.model}:r${req.round}:${h.digest("hex").slice(0, 10)}`
}

interface CacheFile {
  version: 1
  entries: Record<string, unknown>
}

export class RecordingLlmBackend implements LlmBackend {
  readonly name: string
  #inner: LlmBackend
  #path: string
  #cacheOnly: boolean
  #entries: Record<string, Record<string, unknown>>

  constructor(inner: LlmBackend, cachePath: string, opts: { cacheOnly?: boolean } = {}) {
    this.#inner = inner
    this.#path = cachePath
    this.#cacheOnly = opts.cacheOnly ?? false
    this.name = this.#cacheOnly ? `cached(${inner.name})` : `recorded(${inner.name})`
    if (existsSync(cachePath)) {
      const raw = JSON.parse(readFileSync(cachePath, "utf8")) as Partial<CacheFile>
      this.#entries = (raw.entries ?? {}) as Record<string, Record<string, unknown>>
    } else {
      this.#entries = {}
    }
  }

  async propose(req: LlmRequest): Promise<LlmResponse> {
    const key = requestKey(req)
    let hit = this.#entries[key]
    if (!hit && this.#cacheOnly) {
      // Offline replay fallback: match by `(target, model, round)` even if session-local handle IDs differed
      const prefix = `${req.target}:${req.model}:r${req.round}:`
      const fallbackKey = Object.keys(this.#entries).find(k => k.startsWith(prefix))
      if (fallbackKey) hit = this.#entries[fallbackKey]
    }
    if (hit) {
      return {
        model: req.model,
        reasoning: String(hit.reasoning ?? ""),
        summary: String(hit.summary ?? ""),
        proofSketch: typeof hit.proofSketch === "string" ? hit.proofSketch : undefined,
        program: hit.program ? parseProgramJson(hit.program, req.arity, req.isTree) : null,
        candidateRules: Array.isArray(hit.candidateRules) ? (hit.candidateRules as CandidateRule[]) : [],
        ms: Number(hit.ms ?? 0),
        tokens: Number(hit.tokens ?? 0),
        cached: true,
      }
    }
    if (this.#cacheOnly) {
      return {
        model: req.model,
        reasoning: "",
        summary: "",
        program: null,
        candidateRules: [],
        ms: 0,
        tokens: 0,
        cached: true,
        rawError: `offline cache miss for ${key}`,
      }
    }
    const res = await this.#inner.propose(req)
    if (res.program) {
      this.#entries[key] = JSON.parse(
        JSON.stringify(res, (_k, v) => (typeof v === "bigint" ? v.toString() : v)),
      ) as Record<string, unknown>
      writeFileSync(this.#path, JSON.stringify({ version: 1, entries: this.#entries }, null, 2) + "\n", "utf8")
    }
    return res
  }
}

// ---- Deterministic Offline Replay Backend (for vitest CI & reproducible ablations)

export type ReplayHandler = (req: LlmRequest) => Omit<LlmResponse, "ms" | "tokens"> | null

export class ReplayLlmBackend implements LlmBackend {
  readonly name = "replay"
  readonly calls: LlmRequest[] = []
  #handler: ReplayHandler

  constructor(handler: ReplayHandler) {
    this.#handler = handler
  }

  async propose(req: LlmRequest): Promise<LlmResponse> {
    this.calls.push(req)
    const out = this.#handler(req)
    if (!out) {
      return { model: req.model, reasoning: "", summary: "", program: null, candidateRules: [], ms: 0.1, tokens: 0, rawError: "no replay fixture" }
    }
    return { ...out, ms: 0.5, tokens: 250 }
  }
}
