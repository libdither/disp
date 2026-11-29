// The doc-annotation linter (scripts/lint-doc-annotations.ts) and the load graph
// it classifies files by (src/tools/load-graph.ts), on throwaway file trees.

import { describe, it, expect } from "vitest"
import { mkdtempSync, mkdirSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { dirname, join } from "node:path"

import { classifyDispFiles } from "../src/tools/load-graph.js"
import { lint, lintSource, format } from "../scripts/lint-doc-annotations.js"

function tree(files: Record<string, string>): string {
  const root = mkdtempSync(join(tmpdir(), "doc-annotations-"))
  for (const [path, src] of Object.entries(files)) {
    mkdirSync(dirname(join(root, path)), { recursive: true })
    writeFileSync(join(root, path), src)
  }
  return root
}

describe("classifyDispFiles", () => {
  it("distinguishes checked, bootstrap (both raw and checked), raw-only, and root; comments and strings don't count", () => {
    const root = tree({
      "main.disp": [
        `open use "lib/a.disp"`,
        `open use raw "lib/b.disp" {}`,
        `// open use "lib/c.disp"`,
        `note := "use \\"lib/d.disp\\""`,
        `/* use "lib/e.disp" */`,
      ].join("\n").replace(/\\"/g, "'") + "\n",
      "lib/a.disp": `open use raw "b.disp" {}\nopen use raw "both.disp" {}\n`,
      "other.disp": `open use "lib/both.disp"\n`,
      "lib/b.disp": "x := t\n",
      "lib/both.disp": "y := t\n",
      "lib/c.disp": "z := t\n",
      "lib/d.disp": "z := t\n",
      "lib/e.disp": "z := t\n",
      "dir with space/f g.disp": `open use "../lib/c.disp"\n`,
      "archive/old.disp": `open use "../lib/e.disp"\n`,
    })
    expect(Object.fromEntries(classifyDispFiles(root))).toEqual({
      "dir with space/f g.disp": "root",
      "lib/a.disp": "checked",
      "lib/b.disp": "raw",
      "lib/both.disp": "bootstrap",
      "lib/c.disp": "checked",
      "lib/d.disp": "root",
      "lib/e.disp": "root",
      "main.disp": "root",
      "other.disp": "root",
    })
  })
})

describe("lint", () => {
  const ids = (src: string) => lintSource(src, "f.disp", "checked").map(f => [f.kind, f.name, f.bound])

  it("checked ':' and ':=>' are never flagged", () => {
    expect(ids("id : {A : Type} -> A -> A := {A} => {x} => x\nk : {x : Nat} -> Nat :=> x\n")).toEqual([])
  })

  it("flags each '::' declaration once, noting ':=>'", () => {
    expect(ids("f :: Nat -> Nat := {x} => x\ng :: {x : Nat} -> Nat :=> x\nguard(g0) T.h :: Nat := 0\n")).toEqual([
      ["decl", "f", false], ["decl", "g", true], ["decl", "T.h", false],
    ])
  })

  it("reports a record ONCE, under its constructor, not once per accessor", () => {
    expect(ids("record pt :: {x : Nat, y : Nat, z : Nat} -> Pt\nrecord ok : {x : Nat} -> Ok\n")).toEqual([["record", "pt", false]])
  })

  it("a '::' inside a braced field is nested", () => {
    expect(ids("r := { b : Nat := 1; a :: Nat := 0 }\n")).toEqual([["nested", "a", false]])
  })

  it("ignores '::' in comments and strings", () => {
    expect(ids(`// f :: Nat := 0\n/* g :: Nat := 0 */\ns := "h :: Nat"\n`)).toEqual([])
  })

  it("tags each file with its load category and formats GCC-style", () => {
    const root = tree({
      "main.disp": `open use "m.disp"\nopen use raw "r.disp" {}\nmain :: Tree := t\n`,
      "m.disp": "a :: Tree := t\n",
      "r.disp": "b :: Tree := t\n",
    })
    const found = lint(["main.disp", "m.disp", "r.disp"], root)
    expect(found.map(f => [f.file, f.load])).toEqual([["main.disp", "root"], ["m.disp", "checked"], ["r.disp", "raw"]])
    expect(format(found[1])).toBe("m.disp:1:3: warning: doc annotation '::' on declaration 'a' [checked]")
  })

  it("names the file on a parse error", () => {
    const root = tree({ "bad.disp": "f x y\n" })
    expect(() => lint(["bad.disp"], root)).toThrow(/^bad\.disp: /)
  })
})
