// Playground presets: built-in starters, curated examples, carved #syntax frontends,
// and user-saved workspace snapshots persisted in localStorage.
import { examples } from '$lib/disp/examples'
import { SYNTAX_PRESETS } from '$lib/editor/syn-analyzer'
import type { SyntaxViewId } from '$lib/editor/syntax-view'

export type PresetGroup = 'custom' | 'starter' | 'example' | 'syntax'

export interface PresetFile {
  name: string
  content: string
}

export interface PlaygroundPreset {
  id: string
  name: string
  detail?: string
  group: PresetGroup
  files: PresetFile[]
  settings?: {
    checkTypes?: boolean
    live?: boolean
    syntaxView?: SyntaxViewId
  }
}

export const LS_CUSTOM_PRESETS = 'disp-playground-presets-v1'
export const LS_DEFAULT_PRESET = 'disp-playground-default-preset-v1'

export const DEFAULT_PRESET_ID = 'starter-raw'

export const RAW_STARTER_SOURCE = `// Welcome to the Disp playground.
// Edit anything — results and test checks update inline as you type.
// Click any definition or test to inspect its tree on the right.

open use raw "../prelude.disp"

not := {b} => if (b) { false } else { true }
swap := {f, a, b} => f(b, a)

test not(true) = false
test not(false) = true
test swap({x, y} => x, 1, 2) = 2
`

export const TYPED_STARTER_SOURCE = `// Typed Disp starter — verified by the self-checked kernel.
open use "../std.disp"

apply_twice : (Nat -> Nat) -> Nat -> Nat := {f, x} => f(f(x))
test apply_twice(succ, 3) = 5

bool_to_nat : Bool -> Nat := {b} => if (b) { 1 } else { 0 }
test bool_to_nat(true) = 1
test bool_to_nat(false) = 0
`

export const MULTIFILE_MAIN_SOURCE = `// Multi-file starter: imports sibling file ./helper.disp from your workspace.
open use raw "../prelude.disp"
open use raw "./helper.disp"

quadruple := {f, x} => twice(twice(f), x)

test twice({b} => if (b) { false } else { true }, true) = true
test quadruple(succ, 0) = 4
`

export const MULTIFILE_HELPER_SOURCE = `// Workspace helper module — imported by main.disp via \`open use raw "./helper.disp"\`
raw {
  twice := {f, x} => f(f(x))
}
`

export const STARTER_PRESETS: PlaygroundPreset[] = [
  {
    id: 'starter-raw',
    name: 'Blank (Raw)',
    detail: 'Instant raw prelude · no kernel load',
    group: 'starter',
    files: [{ name: 'playground.disp', content: RAW_STARTER_SOURCE }],
    settings: { checkTypes: false, live: true }
  },
  {
    id: 'starter-typed',
    name: 'Blank (Typed / Kernel)',
    detail: 'Verified annotations via std.disp',
    group: 'starter',
    files: [{ name: 'typed.disp', content: TYPED_STARTER_SOURCE }],
    settings: { checkTypes: true, live: true }
  },
  {
    id: 'starter-multifile',
    name: 'Multi-file workspace',
    detail: 'main.disp + helper.disp imported locally',
    group: 'starter',
    files: [
      { name: 'helper.disp', content: MULTIFILE_HELPER_SOURCE },
      { name: 'main.disp', content: MULTIFILE_MAIN_SOURCE }
    ],
    settings: { checkTypes: false, live: true }
  }
]

export const EXAMPLE_PRESETS: PlaygroundPreset[] = examples.map((ex) => ({
  id: `ex-${ex.id}`,
  name: ex.label,
  detail: ex.kernel ? 'Kernel example' : 'Raw example',
  group: 'example',
  files: [{ name: `${ex.id}.disp`, content: ex.source }],
  settings: { checkTypes: ex.kernel }
}))

export const NATIVE_SYNTAX_PRESETS: PlaygroundPreset[] = SYNTAX_PRESETS.filter((p) => p.id !== 'disp').map((p) => ({
  id: `syn-${p.id}`,
  name: `#syntax "${p.id}" (${p.label})`,
  detail: p.frontendPath ? `Carved frontend · ${p.frontendPath}` : 'Carved frontend',
  group: 'syntax',
  files: [{ name: `${p.id}.disp`, content: p.starter }],
  settings: { checkTypes: false, syntaxView: 'disp' }
}))

export function builtinPresets(): PlaygroundPreset[] {
  return [...STARTER_PRESETS, ...EXAMPLE_PRESETS, ...NATIVE_SYNTAX_PRESETS]
}

export function loadCustomPresets(): PlaygroundPreset[] {
  try {
    const raw = localStorage.getItem(LS_CUSTOM_PRESETS)
    if (!raw) return []
    const parsed = JSON.parse(raw)
    if (!Array.isArray(parsed)) return []
    return parsed.filter(
      (p): p is PlaygroundPreset =>
        p &&
        typeof p.id === 'string' &&
        typeof p.name === 'string' &&
        Array.isArray(p.files) &&
        p.files.length > 0
    )
  } catch {
    return []
  }
}

export function saveCustomPresets(presets: PlaygroundPreset[]) {
  try {
    localStorage.setItem(LS_CUSTOM_PRESETS, JSON.stringify(presets))
  } catch {}
}

export function loadDefaultPresetId(): string {
  try {
    return localStorage.getItem(LS_DEFAULT_PRESET) ?? DEFAULT_PRESET_ID
  } catch {
    return DEFAULT_PRESET_ID
  }
}

export function saveDefaultPresetId(id: string) {
  try {
    localStorage.setItem(LS_DEFAULT_PRESET, id)
  } catch {}
}
