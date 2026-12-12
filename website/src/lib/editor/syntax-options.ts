export type SyntaxViewId = 'disp' | 'compact' | 'dense' | 'haskell' | 'rust' | 'python' | 'scheme' | 'elixir'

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
    id: 'compact',
    label: 'Compact',
    group: 'dialect',
    summary: 'Human-terse Disp dialect (same Disp semantics)',
    comment: '//',
    ext: 'c.disp',
    cheatSheet: [
      { syntax: 'f := v', meaning: 'def' },
      { syntax: 'f : T := v', meaning: 'typed' },
      { syntax: '\\x -> b', meaning: 'lambda' },
      { syntax: 'if c ? t : e', meaning: 'branch' },
      { syntax: 'f(x)', meaning: 'call' },
      { syntax: 'test l = r', meaning: 'test' }
    ]
  },
  {
    id: 'dense',
    label: 'Dense',
    group: 'dialect',
    summary: 'Prefix token-terse Disp dialect for LLMs (same Disp semantics)',
    comment: '//',
    ext: 'd.disp',
    cheatSheet: [
      { syntax: '= f v', meaning: 'def' },
      { syntax: ': f T v', meaning: 'typed' },
      { syntax: '\\ x b', meaning: 'lambda' },
      { syntax: '? c t e', meaning: 'branch' },
      { syntax: '@ f x', meaning: 'call' },
      { syntax: '! l r', meaning: 'test' },
      { syntax: '>raw "p"', meaning: 'open raw' }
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
      { syntax: 'test l = r', meaning: 'test' }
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
      { syntax: '(check-equal? l r)', meaning: 'test' }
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
      { syntax: 'f.(x, y)', meaning: 'call' },
      { syntax: 'assert l == r', meaning: 'test' }
    ]
  }
]

export const DISP_DIALECT_VIEWS: SyntaxViewMeta[] = SYNTAX_VIEWS.filter((v) => v.group === 'dialect')
export const FAMILIAR_SKIN_VIEWS: SyntaxViewMeta[] = SYNTAX_VIEWS.filter((v) => v.group === 'skin')

/** Views ordered along a density/idiom continuum: ultra-dense -> compact -> Disp -> skins. */
export const SYNTAX_VIEW_ORDER: readonly SyntaxViewId[] = [
  'dense',
  'compact',
  'disp',
  'haskell',
  'rust',
  'python',
  'scheme',
  'elixir'
]
