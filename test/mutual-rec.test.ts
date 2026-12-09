import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join } from "node:path"
import { describe, expect, it } from "vitest"
import { parseProgram } from "../src/compile.js"
import { parseItems } from "../src/parse.js"
import { lintSource } from "../src/lint/index.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"

describe("mutual recursion sugar (`mutual { ... }`)", () => {
  it("evaluates 2-way, 3-way, multi-arg, shadowed, and monadic point-free mutual blocks", () => {
    const src = `
raw open use raw "lib/prelude.disp"
raw open use raw "lib/nat.disp"
raw open use raw "lib/list.disp"

raw mutual {
	is_even := {n} => if (is_zero(n)) { true } else { is_odd(nat_pred(n)) }
	is_odd := {n} => if (is_zero(n)) { false } else { is_even(nat_pred(n)) }
}

raw mutual {
	let m0 := {n} => if (is_zero(n)) { 0 } else { m1(nat_pred(n)) }
	let m1 := {n} => if (is_zero(n)) { 1 } else { m2(nat_pred(n)) }
	m2 := {n} => if (is_zero(n)) { 2 } else { m0(nat_pred(n)) }
}

raw mutual {
	ping := {n, acc} => if (is_zero(n)) { acc } else { pong(nat_pred(n), succ(acc)) }
	pong := {n, acc} => if (is_zero(n)) { acc } else { ping(nat_pred(n), succ(succ(acc))) }
}

raw mutual {
	shadow_a := {n} => {
		let shadow_b := {k} => succ(k)
		if (is_zero(n)) { shadow_b(4) } else { shadow_a(nat_pred(n)) }
	}
	shadow_b := {n} => if (is_zero(n)) { 99 } else { shadow_a(nat_pred(n)) }
}

// Monadic parser combinator test with point-free \`mutual\` members + \`<-\`
raw let p_pure := {v, toks} => pair("Ok", pair(v, toks))
raw let p_fail := {msg, _toks} => pair("Err", msg)
raw let p_bind := {p, k, toks} => {
	let r := p(toks)
	if (r.fst != "Ok") { r } else { k(r.snd.fst, r.snd.snd) }
}
raw let eff_bind := p_bind
raw let p_sym := {s, toks} =>
	if (not(toks.is_nil) && toks.head == s) { pair("Ok", pair(s, toks.tail)) }
	else { pair("Err", "bad sym") }
raw let p_peek_is := {s, toks} => pair("Ok", pair(not(toks.is_nil) && toks.head == s, toks))

raw mutual {
	p_expr := {
		a <- p_atom
		has_plus <- p_peek_is("+")
		if (has_plus) {
			_ <- p_sym("+")
			b <- p_expr
			p_pure(Nat.add(a, b))
		} else {
			p_pure(a)
		}
	}

	p_atom := {
		is_lp <- p_peek_is("(")
		if (is_lp) {
			_ <- p_sym("(")
			v <- p_expr
			_ <- p_sym(")")
			p_pure(v)
		} else {
			is_one <- p_peek_is("1")
			if (is_one) {
				_ <- p_sym("1")
				p_pure(1)
			} else {
				p_fail("expected atom")
			}
		}
	}
}

raw test is_even(6) = true
raw test is_even(7) = false
raw test is_odd(7) = true
raw test m2(0) = 2
raw test m2(1) = 0
raw test m2(2) = 1
raw test m2(3) = 2
raw test ping(4, 0) = 6
raw test shadow_a(2) = 5
raw test shadow_b(0) = 99
raw test p_expr(["(", "1", "+", "1", ")", "+", "1"]).snd.fst = 3
`
    parseProgram(src, "mutual-test.disp", { raw: true })
  })

  it("keeps 'mutual' contextual as a normal identifier", () => {
    const items = parseItems("mutual := 42\n")
    expect(items).toHaveLength(1)
    expect(items[0].tag === "field" && items[0].name).toBe("mutual")
  })

  it("passes the Disp linter cleanly on mutual + monadic blocks", () => {
    const src = `
// lint-allow-file(no-tree-type, no-raw-tag-pair)
raw open use raw "lib/prelude.disp"
raw open use raw "lib/nat.disp"

raw let p_pure := {v, toks} => pair("Ok", pair(v, toks))
raw let eff_bind := {p, k, toks} => {
	let r := p(toks)
	if (r.fst != "Ok") { r } else {
		let (v, rest) := r.snd
		k(v, rest)
	}
}

raw mutual {
	let helper_a := {n} => if (is_zero(n)) { true } else { helper_b(nat_pred(n)) }
	let helper_b := {n} => if (is_zero(n)) { false } else { helper_a(nat_pred(n)) }
	pub_even := {n} => helper_a(n)
}

raw mutual {
	let m_step := {
		x <- p_pure(1)
		p_pure(x)
	}
	pub_parse := {toks} => m_step(toks)
}
`
    const diags = lintSource(src, "mutual-lint.disp")
    expect(diags).toEqual([])
  })

  it.skipIf(!wasmEvalAvailable())("auto-compiles monadic mutual parser to zero-TApply WTModule", () => {
    const s = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    const dir = mkdtempSync(join(tmpdir(), "disp-mut-wasm-"))
    try {
      const fpath = join(dir, "mut_parser.disp")
      const src = `
raw open use raw "${process.cwd()}/lib/prelude.disp"
raw open use raw "${process.cwd()}/lib/nat.disp"
raw open use raw "${process.cwd()}/lib/list.disp"

raw let p_pure := {v, toks} => pair("Ok", pair(v, toks))
raw let p_fail := {msg, _toks} => pair("Err", msg)
raw let eff_bind := {p, k, toks} => {
	let r := p(toks)
	if (r.fst != "Ok") { r } else {
		let (v, rest) := r.snd
		k(v, rest)
	}
}
raw let p_sym := {s, toks} =>
	if (not(toks.is_nil) && toks.head == s) { pair("Ok", pair(s, toks.tail)) }
	else { pair("Err", "bad sym") }
raw let p_peek_is := {s, toks} => pair("Ok", pair(not(toks.is_nil) && toks.head == s, toks))

raw mutual {
	p_expr := {
		a <- p_atom
		has_plus <- p_peek_is("+")
		if (has_plus) {
			_ <- p_sym("+")
			b <- p_expr
			p_pure(Nat.add(a, b))
		} else {
			p_pure(a)
		}
	}

	p_atom := {
		is_lp <- p_peek_is("(")
		if (is_lp) {
			_ <- p_sym("(")
			v <- p_expr
			_ <- p_sym(")")
			p_pure(v)
		} else {
			is_one <- p_peek_is("1")
			if (is_one) {
				_ <- p_sym("1")
				p_pure(1)
			} else {
				p_fail("expected atom")
			}
		}
	}
}
`
      writeFileSync(fpath, src, "utf8")
      const compiled = autoCompileDispFiles(s, [fpath], {
        raw: true,
        filterNames: new Set(["p_expr"]),
      })
      expect(compiled.compiled.map(c => c.name)).toContain("p_expr")
      const fn = compiled.compiled.find(c => c.name === "p_expr")!
      // Verify zero TApply host bounces inside the compiled Wasm module!
      const instrsJson = JSON.stringify(fn.wasmModule, (_k, v) => typeof v === "bigint" ? v.toString() : v)
      expect(instrsJson).not.toContain('"TApply"')

      // Also execute through registered morphism and check result == 3
      parseProgram(
        src + `\nraw test p_expr(["(", "1", "+", "1", ")", "+", "1"]).snd.fst = 3\n`,
        join(dir, "run.disp"),
        { session: s as unknown as Session<Tree>, raw: true },
      )
    } finally {
      rmSync(dir, { recursive: true, force: true })
      s.dispose()
    }
  })
})
