// The desugar vocabulary: every name the elaborator resolves from scope by
// convention when compiling surface syntax (literals, if/match/projection,
// binder->Pi, record/sum encodings). All such lookups funnel through sugarTree:
// a scope binding `elab_settings` — an association list of (name, payload)
// pairs, first match wins — re-points any target per scope without renaming
// kernel definitions; otherwise the bare name resolves as before.
// Declaration-protocol names (default_guard/let/test/given/check_module, the
// functor face, the guard request record) are deliberately not routed: they
// run while a module is loading, before any user configuration could exist.
import type { Tree } from "../eval/eager.js"
import { elab, type ScopeEntry } from "./state.js"
import { stringToTree } from "./literals.js"
import { SUGAR_PREFIX, sugarVarName, type SugarName } from "./sugar-names.js"

export { SUGAR_PREFIX, sugarVarName, type SugarName }

// First (name, payload) hit in the elab_settings pair-list — a fork spine of
// fork(interned-name, payload) entries, so a settings value is host-walkable
// without the evaluator and a cons-prepend overrides an opened base list.
function settingsTarget(settings: Tree, name: SugarName): Tree | undefined {
  if (!elab.cs.classify || !elab.cs.equal) return undefined
  const key = stringToTree(name)
  let cur = elab.cs.classify(settings)
  while (cur.tag === "fork") {
    const entry = elab.cs.classify(cur.left)
    if (entry.tag === "fork" && elab.cs.equal(entry.left, key)) return entry.right
    cur = elab.cs.classify(cur.right)
  }
  return undefined
}

export function sugarTree(
  lookupEntry: (name: string) => ScopeEntry | undefined,
  name: SugarName,
): Tree | undefined {
  const settings = lookupEntry("elab_settings")?.tree
  if (settings != null) {
    const hit = settingsTarget(settings, name)
    if (hit != null) return hit
  }
  return lookupEntry(name)?.tree
}

// .fst/.snd are pair projections wherever pair_fst/pair_snd are in scope. An
// elab_settings entry re-points them (the archived kernel routes them back to
// its record cut); otherwise they resolve to the scope's pair_fst/pair_snd.
export function pairAccessor(
  lookupEntry: (name: string) => ScopeEntry | undefined,
  which: "fst" | "snd",
): Tree | undefined {
  const settings = lookupEntry("elab_settings")?.tree
  const raw = lookupEntry(which === "fst" ? "pair_fst" : "pair_snd")?.tree
  if (settings == null) return raw
  return settingsTarget(settings, which) ?? raw
}
