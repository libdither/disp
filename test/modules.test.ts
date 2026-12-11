// Host-side pins for the given layer's REJECTIONS (a bad instantiation is a
// load failure, so it can only be asserted from outside the module). The
// positive lifecycle lives in archive/live-kernel/tests/given.test.disp; the
// design is MODULES.md (slice 1). These cases pin DRIVER machinery and run
// against the archived live kernel, whose protocol they grew up with; the
// promoted kernel's own protocol is pinned in lib/kernel/*.test.disp.

import { describe, it, expect, beforeAll, beforeEach, afterEach, afterAll } from "vitest"
import { join } from "node:path"
import { mkdtempSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { parseProgram, collectSessionRoots } from "../src/compile.js"
import { getBackend, defaultBackendName } from "../src/eval/registry.js"
import { loadMemoCache, primaryMemoCacheDir, saveMemoCache } from "../src/eval/memo-cache.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"

const HERE = join(process.cwd(), "lib/tests/_modules_host.disp")
const ARCHIVE_MEMO = "memo-archive.bin"
const K = `open use "../../archive/live-kernel/kernel/prelude.disp"
`
type ScopedSession = Session<Tree> & {
  beginScope?(): void
  endScope?(keep: Tree[]): void
  clearCaches?(): void
  dispose?(): void
}
// One shared native-backend session (the guards.test.ts pattern): the kernel is
// elaborated once for all cases, warmed from `memo-archive.bin`.
let session!: ScopedSession
const run = (src: string) => parseProgram(src, HERE, { session, allowUnverified: true })

beforeAll(() => {
  session = getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName)
    .createSession() as unknown as ScopedSession
  loadMemoCache(session, { exactName: ARCHIVE_MEMO, recordCosts: true })
})
beforeEach(() => { session.beginScope?.() })
afterEach(() => {
  if (session.endScope) session.endScope(collectSessionRoots(session))
  else session.clearCaches?.()
})
afterAll(() => {
  saveMemoCache(session, join(primaryMemoCacheDir(), ARCHIVE_MEMO))
  session.dispose?.()
})

// A tmp fixture next to nothing: it must open the kernel itself (hermetic-ready),
// via absolute-ish paths back into the repo's lib/.
const LIB = join(process.cwd(), "lib")
const ARCHIVE = join(process.cwd(), "archive/live-kernel")
function tmpModule(name: string, body: string): string {
  const dir = mkdtempSync(join(tmpdir(), "disp-mod-"))
  const path = join(dir, name)
  writeFileSync(path, `open use "${ARCHIVE}/kernel/prelude.disp"\n` + body)
  return path
}

describe("module dependencies (given) rejections", () => {
  it("a bare CHECKED use denotes the functor face; a bare RAW use still errors", () => {
    // Slice 2: `use "f"` on a given-bearing module is the module-as-function
    // tuple (positive pins in given.test.disp). Raw has no typ and no hyp to
    // mint, so its context stays explicit (`use raw "f" {}`).
    expect(() => run(K + `m := use "../../archive/live-kernel/tests/given_mod.disp"\nx := m.typ\n`)).not.toThrow()
    expect(() => run(K + `open use raw "../../archive/live-kernel/tests/given_mod.disp"\n`))
      .toThrow(/declares given\(s\) add.*pass a context explicitly/)
  }, 300000)

  it("a module the abstract pass cannot elaborate falls back to the explicit-context error", () => {
    // A SELF-typed given (`given T : T`, the kernel-universe knot) cannot mint a
    // hyp without its fill: the annotation compiles before anything binds T.
    const p = tmpModule("selfty.disp", `given T : T\nx : T := t\n`)
    expect(() => run(K + `m := use "${p}"\n`))
      .toThrow(/cannot build the functor face.*pass a context explicitly/)
  }, 120000)

  it("an empty fill record still misses the required given", () => {
    expect(() => run(K + `m := use "../../archive/live-kernel/tests/given_mod.disp" {}\n`))
      .toThrow(/unfilled given\(s\) add/)
  }, 120000)

  it("an unknown fill name is rejected", () => {
    expect(() => run(K + `m := use "../../archive/live-kernel/tests/given_mod.disp" { add := ({x} => {y} => x), bogus := t }\n`))
      .toThrow(/unknown fill 'bogus'/)
  }, 120000)

  it("an ill-typed fill fails the deferred linking check", () => {
    expect(() => run(K + `m := use "../../archive/live-kernel/tests/given_mod.disp" { add := t }\n`))
      .toThrow(/given 'add'/)
  }, 120000)

  it("the root module cannot declare dependencies", () => {
    expect(() => run(`given x : Nat\nfoo := t\n`))
      .toThrow(/root module cannot declare dependencies/)
    // the block form desugars to the same declarations, so the same driver rule fires
    expect(() => run(`open given { x : Nat }\nfoo := t\n`))
      .toThrow(/root module cannot declare dependencies/)
  }, 120000)

  it("duplicate givens are rejected", () => {
    const p = tmpModule("dup.disp", `given a : Nat\ngiven a : Nat\nx := a\n`)
    expect(() => run(K + `m := use "${p}" { a := zero }\n`))
      .toThrow(/duplicate dependency/)
  }, 120000)

  it("a given needs a type annotation", () => {
    const p = tmpModule("unty.disp", `given b := t\nx := b\n`)
    expect(() => run(K + `m := use "${p}" {}\n`))
      .toThrow(/needs a type annotation/)
  }, 120000)

  it("raw binds NOTHING for an unfilled given: values referencing it error as unbound", () => {
    // Nothing implicit flows under `use raw {}` — an unfilled, undefaulted given
    // is simply absent from the module's scope.
    const p = tmpModule("rawval.disp", `raw {\n\topen use raw "${LIB}/prelude.disp"\n\tgiven f : Nat -> Nat\n\tapplied := f(zero)\n}\n`)
    expect(() => run(K + `open use raw "${p}" {}\n`))
      .toThrow(/unresolved free variable f/)
    // annotation-only givens load fine raw (annotations drop — the kernel bootstrap)
    const q = tmpModule("rawann.disp", `raw {\n\topen use raw "${LIB}/prelude.disp"\n\tgiven T : Type\n\tx : T := zero\n}\n`)
    expect(() => run(K + `open use raw "${q}" {}\n`)).not.toThrow()
    // and an explicit fill under raw binds as usual
    expect(() => run(K + `open use raw "${p}" { f := succ }\ncheck := applied\n`)).not.toThrow()
  }, 120000)

  it("uniform raw blocks: use raw loads only raw items while use loads both raw and non-raw items", () => {
    const hybrid = tmpModule("hybrid_raw.disp", `
raw {
\topen use raw "${LIB}/prelude.disp"
\tbase_fn : Nat -> Nat := {n} => succ(n)
}
checked_only : Nat -> Nat := {n} => base_fn(base_fn(n))
`)
    // `use raw` sees `base_fn` but NOT `checked_only`
    expect(() => run(`open use raw "${hybrid}"\nx := base_fn(t)\n`)).not.toThrow()
    expect(() => run(`open use raw "${hybrid}"\nx := checked_only(t)\n`)).toThrow(/unresolved free variable checked_only/)
    // normal `use` sees BOTH `base_fn` and `checked_only`
    expect(() => run(`open use "${hybrid}"\nx := checked_only(t)\n`)).not.toThrow()
  }, 120000)

  it("hermetic: a used module cannot see the use site's scope", () => {
    const p = tmpModule("leaky.disp", `x := secret\n`)
    expect(() => run(K + `secret := t\nm := use "${p}"\n`))
      .toThrow(/unresolved free variable secret/)
  }, 120000)

  it("hermetic: policy shadowing is file-local (a shadowed `let` does not leak into used modules)", () => {
    const p = tmpModule("polmod.disp", `let hidden := t\nvisible := t(t)\n`)
    const shadow = `let := {req} => { value := req.value; ty := req.ty; guard := req.guard; private := false; param := false }\n`
    // The module elaborates under its OWN pristine `let`: hidden stays private
    // even though the use site shadowed `let` into an exporting decorator.
    expect(() => run(K + shadow + `m := use "${p}"\nopen m\ncheck := visible\n`)).not.toThrow()
    expect(() => run(K + shadow + `m := use "${p}"\nopen m\ncheck := hidden\n`))
      .toThrow(/unresolved free variable hidden/)
  }, 120000)

  it("a shadowed `given` producing a param request is rejected (dynamic givens)", () => {
    expect(() => run(K
      + `given := {req} => { value := req.value; ty := req.ty; guard := req.guard; private := false; param := true }\n`
      + `given x : Nat := zero\n`))
      .toThrow(/dynamic givens are unsupported/)
  }, 120000)

  // TWO KERNELS, ONE SESSION. The declaration protocol's vocabulary (default_guard,
  // let, test, given) is defined by whichever kernel a module opens, and the main
  // kernel and the archived live kernel both ship a full protocol. The driver's "is
  // this name still its kernel's value, or has a scope shadowed it?" check therefore
  // has to hold a SET per name, not one winner per session: with a single winner the
  // second kernel to load looked shadowed, its `given` items fell through to the
  // request path, and `Type : Type` compiled its annotation against an absent
  // binding. That once made every live-kernel file that followed the (then-)standalone
  // kernel in a shared session die on `unresolved free variable Type` — a whole CI
  // shard.
  it("a second kernel in the same session does not shadow the first's vocabulary", () => {
    // A FRESH session, and the main kernel loads FIRST: the shared session above
    // has already loaded the archived kernel, which would hide the ordering.
    const fresh = getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName)
      .createSession() as unknown as ScopedSession
    loadMemoCache(fresh, { exactName: ARCHIVE_MEMO })
    const runFresh = (src: string, allowUnverified = false) =>
      parseProgram(src, HERE, { session: fresh, allowUnverified })
    try {
      expect(() => runFresh(
        `open use raw "${LIB}/prelude.disp"\nopen use "${LIB}/surface.disp"\ncheck := Nat(2)\n`))
        .not.toThrow()
      expect(() => runFresh(K + `check := succ(zero)\n`, true)).not.toThrow()
    } finally {
      fresh.dispose?.()
    }
  }, 180000)
})

describe("checked block-let annotations", () => {
  // A block-let's `: T` is a checked claim when the value and type both close:
  // it joins the module's deferred verify batch as a pseudo-entry. Open values
  // (under enclosing binders) stay documentation-only, and raw loads drop
  // annotations as always.
  it("a well-typed block-let annotation loads; an ill-typed one fails the module batch", () => {
    const good = tmpModule("letann_good.disp", `x := { let two : Nat := 2\n succ(two) }\n`)
    expect(() => run(K + `m := use "${good}"\n`)).not.toThrow()
    const bad = tmpModule("letann_bad.disp", `x := { let two : Bool := 2\n succ(two) }\n`)
    expect(() => run(K + `m := use "${bad}"\n`)).toThrow(/does not inhabit/)
  }, 300000)

  it("an open block-let annotation (under enclosing binders) stays unchecked", () => {
    const p = tmpModule("letann_open.disp", `f := {n} => { let bad : Bool := succ(n)\n succ(bad) }\n`)
    expect(() => run(K + `m := use "${p}"\n`)).not.toThrow()
  }, 120000)
})
