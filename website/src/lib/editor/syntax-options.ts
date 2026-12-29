export type SyntaxViewId =
  | 'disp'
  | 'haskell'
  | 'rust'
  | 'python'
  | 'scheme'
  | 'elixir'
  | 'apl'
  | 'shell'
  | 'forth'
  | 'math'

export type SyntaxViewGroup = 'dialect' | 'skin'

export interface SyntaxCheatItem {
  syntax: string
  meaning: string
}

export interface SyntaxViewMeta {
  id: SyntaxViewId
  label: string
  group: SyntaxViewGroup
  summary: string
  comment: string
  ext: string
  cheatSheet: SyntaxCheatItem[]
}

export const SYNTAX_VIEWS: SyntaxViewMeta[] = [
  {
    id: 'disp',
    label: 'Disp',
    group: 'dialect',
    summary: 'Canonical Disp source of truth',
    comment: '//',
    ext: 'disp',
    cheatSheet: [
      { syntax: 'f := v', meaning: 'def' },
      { syntax: 'f : T := v', meaning: 'typed' },
      { syntax: '{x} => b', meaning: 'lambda' },
      { syntax: 'if (c) { t } else { e }', meaning: 'branch' },
      { syntax: 'test l = r', meaning: 'test' }
    ]
  },
  {
    id: 'haskell',
    label: 'Haskell',
    group: 'skin',
    summary: 'Pure Disp expressions in Haskell-style syntax',
    comment: '--',
    ext: 'hs',
    cheatSheet: [
      { syntax: 'f x = b', meaning: 'def' },
      { syntax: 'f :: T', meaning: 'sig' },
      { syntax: '\\x -> b', meaning: 'lambda' },
      { syntax: 'if c then t else e', meaning: 'branch' },
      { syntax: 'f x y', meaning: 'call' },
      { syntax: 'test l == r', meaning: 'test' }
    ]
  },
  {
    id: 'rust',
    label: 'Rust',
    group: 'skin',
    summary: 'Pure Disp expressions in Rust-style syntax (no mut/borrow runtime)',
    comment: '//',
    ext: 'rs',
    cheatSheet: [
      { syntax: 'pub fn f(x) { b }', meaning: 'fn' },
      { syntax: '|x| b', meaning: 'closure' },
      { syntax: 'if c { t } else { e }', meaning: 'branch' },
      { syntax: 'f(x, y)', meaning: 'call' },
      { syntax: 'assert_eq!(l, r);', meaning: 'test' }
    ]
  },
  {
    id: 'python',
    label: 'Python',
    group: 'skin',
    summary: 'Pure Disp expressions in Python-style syntax (pure expressions only)',
    comment: '#',
    ext: 'py',
    cheatSheet: [
      { syntax: 'def f(x): return b', meaning: 'fn' },
      { syntax: 'lambda x: b', meaning: 'lambda' },
      { syntax: 't if c else e', meaning: 'branch' },
      { syntax: 'f(x, y)', meaning: 'call' },
      { syntax: 'assert l == r', meaning: 'test' }
    ]
  },
  {
    id: 'scheme',
    label: 'Scheme',
    group: 'skin',
    summary: 'Pure Disp expressions in Scheme S-expression syntax',
    comment: ';',
    ext: 'scm',
    cheatSheet: [
      { syntax: '(define (f x) b)', meaning: 'fn' },
      { syntax: '(lambda (x) b)', meaning: 'lambda' },
      { syntax: '(if c t e)', meaning: 'branch' },
      { syntax: '(f x y)', meaning: 'call' },
      { syntax: '(test l r)', meaning: 'test' }
    ]
  },
  {
    id: 'elixir',
    label: 'Elixir',
    group: 'skin',
    summary: 'Pure Disp expressions in Elixir-style syntax',
    comment: '#',
    ext: 'ex',
    cheatSheet: [
      { syntax: 'def f(x), do: b', meaning: 'fn' },
      { syntax: 'fn x -> b end', meaning: 'lambda' },
      { syntax: 'if c, do: t, else: e', meaning: 'branch' },
      { syntax: 'f(x, y)', meaning: 'call' },
      { syntax: 'assert l == r', meaning: 'test' }
    ]
  },
  {
    id: 'apl',
    label: 'APL',
    group: 'skin',
    summary: 'Pure Disp expressions in APL-inspired symbolic dfn syntax',
    comment: '⍝',
    ext: 'apl',
    cheatSheet: [
      { syntax: 'f ← {x ⊢ b}', meaning: 'dfn' },
      { syntax: 'c: t ⋄ e', meaning: 'guard' },
      { syntax: 'f x y', meaning: 'apply' },
      { syntax: '⊢ l ≡ r', meaning: 'assert' },
      { syntax: '⎕CY "p"', meaning: 'import' }
    ]
  },
  {
    id: 'shell',
    label: 'Shell',
    group: 'skin',
    summary: 'Pure Disp expressions in POSIX shell script syntax',
    comment: '#',
    ext: 'sh',
    cheatSheet: [
      { syntax: 'f() { local x=$1; b; }', meaning: 'fn' },
      { syntax: 'if c; then t; else e; fi', meaning: 'branch' },
      { syntax: '$(f x y)', meaning: 'call' },
      { syntax: 'test l = r', meaning: 'test' },
      { syntax: 'source "p"', meaning: 'import' }
    ]
  },
  {
    id: 'forth',
    label: 'Forth',
    group: 'skin',
    summary: 'Pure Disp expressions in postfix Forth stack syntax',
    comment: '\\',
    ext: 'fs',
    cheatSheet: [
      { syntax: ': f ( x -- y ) b ;', meaning: 'word' },
      { syntax: 'c if t else e then', meaning: 'branch' },
      { syntax: 'x y f', meaning: 'postfix' },
      { syntax: 'T{ l -> r }T', meaning: 'test' },
      { syntax: 'include "p"', meaning: 'import' }
    ]
  },
  {
    id: 'math',
    label: 'Math',
    group: 'skin',
    summary: 'Pure Disp expressions rendered as typeset mathematical notation (KaTeX)',
    comment: '%',
    ext: 'tex',
    cheatSheet: [
      { syntax: 'f : A → B ≜ x ↦ b', meaning: 'def' },
      { syntax: '(t if c, e otherwise)', meaning: 'cases' },
      { syntax: '{x ∈ T | P(x)}', meaning: 'refine' },
      { syntax: '⊢ l = r', meaning: 'theorem' },
      { syntax: 'open "p"', meaning: 'import' }
    ]
  }
]

export const DISP_DIALECT_VIEWS: SyntaxViewMeta[] = SYNTAX_VIEWS.filter((v) => v.group === 'dialect')
export const FAMILIAR_SKIN_VIEWS: SyntaxViewMeta[] = SYNTAX_VIEWS.filter((v) => v.group === 'skin')

/** Views starting from canonical Disp and sweeping through distinct syntactic paradigms. */
export const SYNTAX_VIEW_ORDER: readonly SyntaxViewId[] = [
  'disp',
  'haskell',
  'rust',
  'python',
  'scheme',
  'elixir',
  'apl',
  'shell',
  'forth',
  'math'
]
