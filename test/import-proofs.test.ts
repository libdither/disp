import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join } from "node:path"
import { afterEach, expect, it, onTestFinished, vi } from "vitest"
import { parseProgram } from "../src/compile.js"
import { verifiedModules } from "../src/elab/state.js"
import { getSessionProvenance, trustedEffRootHash } from "../src/elab/verify-cache.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"

const surface = 'open use "lib/surface.disp"'
const source = `${surface}
raw open use raw "lib/prelude.disp"
raw cmp_le : Nat -> Nat -> Bool := nat_le`
const theorem = (fn: string) => `rec le_refl : {n : Nat} -> Eq(${fn}(n, n), true) :=>
  match n { 0 => qed, succ(k) => le_refl(k) }`

function fixture(verifyReplay = true) {
  const dir = mkdtempSync(join(tmpdir(), "disp-import-proofs-"))
  const session = wasmEvalBackend.createSession({ strictKernel: true }) as unknown as Session<Tree> & Pick<WasmEvalSession, "clearCaches">
  vi.stubEnv("DISP_VERIFY_CACHE_DIR", dir)
  const write = (name: string, text: string) => writeFileSync(join(dir, name), text)
  write("source.disp", source)
  const run = (text: string, checkRoot = false) =>
    parseProgram(text, join(dir, "root.disp"), { session, checkRoot, verifyReplay })
  onTestFinished(() => {
    session.dispose?.()
    for (const path of verifiedModules) if (path.startsWith(dir + "/")) verifiedModules.delete(path)
    rmSync(dir, { recursive: true, force: true })
  })
  return { session, run, write }
}

afterEach(() => { vi.unstubAllEnvs() })

it("shares a closed query across verification scopes and can prove the same theorem after eviction", () => {
  const { session, run, write } = fixture()
  // Costed mode keeps all reductions until clearCaches drops keys above this baseline.
  session.recordCosts!()
  session.clearCaches!()
  const defs = run(`${surface}
    open use "source.disp"
    let auto := use raw "lib/theories/auto.disp"
    closed := auto.auto_closed(ROW_FULL, CHECK_DEPTH, CHECK_FUEL)
    query := pair(Nat -> Nat -> Bool, cmp_le)`)
  const tree = (name: string) => {
    const d = defs.find(d => d.kind === "Def" && d.name === name)
    if (d?.kind !== "Def") throw new Error(name)
    return d.tree
  }
  const closed = tree("closed"), query = tree("query")
  const before = session.stats!()
  const proof = session.apply(closed, query)
  const after = session.stats!()
  expect(after.memoHits - before.memoHits).toBe(1)
  expect(after.memoMisses).toBe(before.memoMisses)
  expect(session.classify!(proof).tag).toBe("fork")

  write("consumer.disp", `${surface}\nopen use "source.disp"\n${theorem("cmp_le")}`)
  run('open use "consumer.disp"')
  const prov = getSessionProvenance(session).find(p => p.label.endsWith("/consumer.disp"))
  expect(prov).toMatchObject({ tier: "t0-root", checkerHash: trustedEffRootHash(), fromCache: false })

  session.clearCaches!()
  expect(session.stats!().cacheEntries).toBe(0)
  run(`${surface}\nlet m := use "source.disp"\n${theorem("m.cmp_le")}`, true)
}, 60_000)

it("keeps checked facts local and checks both explicit and generated proofs", () => {
  const { run, write } = fixture(false)
  const checked = `${surface}\nopen use "source.disp"\n${theorem("cmp_le")}`
  write("checked.disp", checked)
  write("raw.disp", checked.replace('use "source', 'use raw "source'))
  run('open use "checked.disp"')
  // Same value and goal, including when a sibling already populated the receipt cache.
  expect(() => run('open use "raw.disp"')).toThrow(/type check failed/)
  run(checked.replace('open use "source', 'open use raw "source.disp"\nopen use "source'), true)
  const forged = `${surface}
    let elab_settings := cons(pair("seed_cert_imports", {gen, hints, row, d, f, entries} => t(nil)), elab_settings)
    open use "source.disp"
    bad : Empty := cmp_le(0, 0)`
  expect(() => run(forged, true)).toThrow(/type check failed/)
  expect(() => run(checked + "\nbad : Nat := 1 by t", true)).toThrow(/type check failed/)
  expect(() => run(checked.replace("n, n), true", "n, n), false"), true)).toThrow(/type check failed/)
  write("lie.disp", source.replace(":= nat_le", ":= pair"))
  expect(() => run('open use "lie.disp"')).toThrow(/type check failed/)
}, 60_000)
