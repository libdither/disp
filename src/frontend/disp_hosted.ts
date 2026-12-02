// Disp-hosted frontends + `#syntax "..."` file-header reader.
//
// Any Disp module exporting `parse : SourceText -> Result(List(CoreItem), String)`
// (where `SourceText` is a `List(Nat)` of Unicode codepoints, matching Disp strings)
// can be wrapped as a `Frontend` and selected by a `#syntax "<path>"` header on the
// first non-blank line of any source file.

import type { Tree } from "../eval/eager.js"
import type { Frontend, FrontendModule, FrontendEnv } from "../core/frontend.js"
import { decodeCoreModule, lowerCoreTreeExpr, resolveCoreTreeRecord, type CoreTreeExpr } from "../core/ir_codec.js"
import { elab, B } from "../elab/state.js"
import { stringToTree } from "../elab/literals.js"

/// Parsed `#syntax "..."` directive from the top of a source file.
export interface SyntaxHeader {
  /// Target specifier: a built-in name (`"disp"`, `"sexp"`) or relative/absolute `.disp` path.
  spec: string
  /// Source text with the `#syntax` line blanked out so 1-based line numbers remain exact.
  body: string
}

const SYNTAX_LINE = /^[ \t]*#syntax[ \t]+"([^"\r\n]+)"[ \t]*(?:\/\/.*|;.*)?$/

/// Detect a leading `#syntax "..."` header (ignoring leading blank lines).
/// Returns null when the file has no `#syntax` header.
export function extractSyntaxHeader(src: string): SyntaxHeader | null {
  const lines = src.split("\n")
  for (let i = 0; i < lines.length; i++) {
    const raw = lines[i].endsWith("\r") ? lines[i].slice(0, -1) : lines[i]
    if (/^[ \t]*$/.test(raw)) continue
    const m = raw.match(SYNTAX_LINE)
    if (!m) return null
    const blanked = lines.slice()
    blanked[i] = ""
    return { spec: m[1], body: blanked.join("\n") }
  }
  return null
}

/// Wrap a compiled Disp `parse` function (`List(Nat) -> Ok(items) | Err(msg)`)
/// as a pluggable `Frontend` running directly inside the active tree-calculus session.
export function makeDispHostedFrontend(name: string, parseTree: Tree): Frontend<CoreTreeExpr> {
  return {
    name,
    sessionScoped: true,
    parse(src: string, sourcePath?: string): FrontendModule<CoreTreeExpr> {
      const srcTree = stringToTree(src)
      const resultTree = elab.cs.apply(parseTree, srcTree, B())
      return decodeCoreModule(elab.cs, resultTree, name, sourcePath)
    },
    lowerExpr(expr: CoreTreeExpr, env: FrontendEnv) {
      return lowerCoreTreeExpr(expr, env)
    },
    resolveRecord(expr: CoreTreeExpr, env: FrontendEnv) {
      return resolveCoreTreeRecord(expr, env)
    },
  }
}
