import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { expect, it } from "vitest"
import { parseProgram, collectSessionRoots } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { GraphStore } from "../src/graph/store.js"
import { hydrateScopeEntry, saveModuleSnapshot } from "../src/graph/unison.js"
import { getSessionProvenance } from "../src/elab/verify-cache.js"

const lib = resolve(import.meta.dirname, "../lib")
const surface = `open use "${lib}/surface.disp"`

it("shares checked dependencies across a diamond and replays the same certificate after eviction", () => {
  const dir = mkdtempSync(join(tmpdir(), "disp-dag-"))
  const s = wasmEvalBackend.createSession() as WasmEvalSession
  const session = s as unknown as Session<Tree>
  const root = join(dir, "root.disp")
  const write = (name: string, body: string) => writeFileSync(join(dir, name), surface + "\n" + body + "\n")
  const load = (src: string) => parseProgram(src + "\n", root, { session, verifyReplay: true })
  const pair = (v: Tree) => {
    const c = session.classify!(v)
    if (c.tag !== "fork") throw new Error("expected a pair")
    return [c.left, c.right] as const
  }
  const imports = (cert: Tree) => pair(pair(cert)[1])[0]
  try {
    write("left.disp", `open use "${lib}/nat.disp"
rec le_refl : {n : Nat} -> Eq(Nat.le(n, n), true) :=>
  if (is_zero(n)) { qed } else { le_refl(nat_pred(n)) }`)
    write("right.disp", `open use "${lib}/nat.disp"
rec mul : {a : Nat, b : Nat} -> Nat :=>
  if (is_zero(a)) { zero } else { Nat.add(b, mul(nat_pred(a), b)) }`)
    write("diamond.disp", `open use "left.disp"
let right := use "right.disp"
let triple : Nat -> Nat := {n} => right.mul(n, 3)
result : Nat := seq(le_refl(3), triple(4))`)
    const [result] = load('open use "diamond.disp"')
    if (result.kind !== "Def" || !result.checkedExport) throw new Error("missing checked export")
    expect(result.checkedExport.index).toBe(1) // private triple precedes the export
    const certificate = result.checkedExport.certificate()
    const [a, rest] = pair(imports(certificate))
    const [b, end] = pair(rest)
    expect(end).toBe(session.leaf())
    const dep = (edge: Tree) => {
      const [child, tail] = pair(imports(pair(edge)[0]))
      expect(tail).toBe(session.leaf())
      expect(pair(pair(child)[1])[1]).toBe(session.leaf()) // one selected index
      return pair(child)[0]
    }
    expect(dep(a)).toBe(dep(b))
    const raw = load(`open use raw "${lib}/nat.disp"`)
    const checked = load(`open use "${lib}/nat.disp"`)
    for (const name of ["Nat.le", "Nat.add", "Nat.mul"]) {
      const field = (items: typeof raw) => items.find(d => d.kind === "Def" && d.name === name)
      const x = field(raw), y = field(checked)
      if (x?.kind !== "Def" || y?.kind !== "Def") throw new Error(name)
      expect(x.checkedExport).toBeUndefined()
      expect(y.checkedExport).toBeDefined()
      expect(x.tree).toBe(y.tree)
    }
    const [kernel] = load(`open use "${lib}/../core/kernel.disp"\nverify := check_mod`)
    if (kernel.kind !== "Def") throw new Error("missing checker")
    const replay = () => {
      const before = s.stats!().steps
      expect(session.apply(kernel.tree, certificate)).toBe(session.leaf())
      return s.stats!().steps - before
    }
    s.beginScope!()
    replay()
    s.endScope!([...collectSessionRoots(session), kernel.tree, certificate] as unknown as number[])
    const warm = replay()
    expect(warm).toBe(0)
    // Switching from the direct-mapped memo to cost recording creates an empty
    // memo in the same arena. clearCaches only records a baseline on its first call.
    s.recordCosts!()
    expect(replay()).toBeGreaterThan(warm)
    expect(getSessionProvenance(session).some(p => p.label.endsWith("diamond.disp") && p.tier === "t0-root")).toBe(true)
  } finally {
    s.dispose()
    rmSync(dir, { recursive: true, force: true })
  }
}, 120_000)

it("imports public workers used by a transparent wrapper and diagnoses only the bad root entry", () => {
  const dir = mkdtempSync(join(tmpdir(), "disp-worker-"))
  const session = wasmEvalBackend.createSession() as unknown as Session<Tree>
  try {
    writeFileSync(join(dir, "workers.disp"), `${surface}
let privateVal : Nat := 0
unrelated : Nat := 1
rec copy : Nat -> Nat := {n} => if (is_zero(n)) { 0 } else { succ(copy(nat_pred(n))) }
wrapped : Nat -> Nat := {n} => succ(copy(n))
`)
    const root = join(dir, "root.disp")
    const src = `${surface}
open use "workers.disp"
good : Nat -> Nat := {n} => wrapped(n)
`
    const opts = { session, checkRoot: true, verifyReplay: true }
    const wrapped = parseProgram('open use "workers.disp"\n', root, { session }).find(d => d.kind === "Def" && d.name === "wrapped")
    expect(wrapped?.kind === "Def" && wrapped.checkedExport?.uses).toEqual([2])
    expect(() => parseProgram(src, root, opts)).not.toThrow()
    expect(() => parseProgram(src + "bad : Empty := t\n", root, opts)).toThrow(/failing entry: bad /)
  } finally {
    session.dispose?.()
    rmSync(dir, { recursive: true, force: true })
  }
}, 120_000)

it("rechecks the obligations of guarded replacements in the importing context", () => {
  const dir = mkdtempSync(join(tmpdir(), "disp-guard-"))
  const session = wasmEvalBackend.createSession() as unknown as Session<Tree>
  try {
    writeFileSync(join(dir, "base.disp"), `${surface}
open use raw "${lib}/guards.disp"
guard(fn_equiv_guard(Nat)) rec copy : Nat -> Nat := {n} =>
  if (is_zero(n)) { zero } else { succ(copy(nat_pred(n))) }
`)
    const check = (name: string, value: string) => {
      writeFileSync(join(dir, name), `${surface}
open use "base.disp"
let candidate : Nat -> Nat := {n} => ${value}
let rec same := {n} => if (is_zero(n)) { qed } else { same(nat_pred(n)) }
copy := { new := candidate; proof := same }
`)
      parseProgram(`open use "${name}"\n`, join(dir, "root.disp"), { session, verifyReplay: true })
    }
    check("identity.disp", "n")
    expect(() => check("successor.disp", "succ(n)")).toThrow(/rejected by its guard/)
  } finally {
    session.dispose?.()
    rmSync(dir, { recursive: true, force: true })
  }
}, 120_000)

it("preserves shared certificate identity and field indices across graph snapshots", () => {
  const dir = mkdtempSync(join(tmpdir(), "disp-dag-graph-"))
  const a = wasmEvalBackend.createSession() as unknown as Session<Tree>
  const b = wasmEvalBackend.createSession() as unknown as Session<Tree>
  try {
    const store = new GraphStore(dir)
    const nil = a.leaf()
    const certificate = () => a.fork(nil, a.stem(nil))
    const { snapshot } = saveModuleSnapshot(store, a, {
      absPath: join(dir, "pair.disp"), sourceText: "first := t\nsecond := t(t)\n",
      frontendName: "disp", raw: false, fillSignature: "",
      entry: {
        fields: ["first", "second"], fieldTrees: [nil, a.stem(nil)],
        fieldExports: [{ certificate, index: 1 }, { certificate, index: 3, uses: [1] }],
      },
    })
    const fields = hydrateScopeEntry(store, b, snapshot)?.fieldExports
    expect(fields?.map(field => field?.index)).toEqual([1, 3])
    expect(fields?.[1]?.uses).toEqual([1])
    expect(fields?.[0]?.certificate).toBe(fields?.[1]?.certificate)
    expect(fields?.[1]?.certificate()).toBe(b.fork(b.leaf(), b.stem(b.leaf())))
  } finally {
    a.dispose?.()
    b.dispose?.()
    rmSync(dir, { recursive: true, force: true })
  }
})

it("does not publish a stale barrel under the hash of an edited dependency", () => {
  const dir = mkdtempSync(join(tmpdir(), "disp-dag-edit-"))
  const graphStore = new GraphStore(dir)
  const a = wasmEvalBackend.createSession() as unknown as Session<Tree>
  const b = wasmEvalBackend.createSession() as unknown as Session<Tree>
  try {
    const dep = join(dir, "value.disp")
    writeFileSync(dep, "value := t\n")
    writeFileSync(join(dir, "barrel.disp"), 'open use "value.disp"\n')
    const load = (session: Session<Tree>, edit = false) => {
      const [item] = parseProgram('open use "barrel.disp"\n', join(dir, "root.disp"), {
        session, graphStore,
        onItem(event) {
          if (edit && event.sourcePath === dep && event.name === "value") writeFileSync(dep, "value := t(t)\n")
        },
      })
      if (item?.kind !== "Def") throw new Error("missing value")
      return item.tree
    }
    expect(load(a, true)).toBe(a.leaf())
    expect(load(b)).toBe(b.stem(b.leaf()))
    expect(load(a)).toBe(a.stem(a.leaf()))
  } finally {
    a.dispose?.()
    b.dispose?.()
    rmSync(dir, { recursive: true, force: true })
  }
})
