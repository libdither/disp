export interface TocChild {
  id: string
  title: string
}
export interface TocEntry {
  id: string
  title: string
  children?: TocChild[]
}

export const toc: TocEntry[] = [
  {
    id: 'taste',
    title: 'Disp in two minutes',
    children: [
      { id: 'first-program', title: 'A real checked program' },
      { id: 'the-bet', title: 'The idea behind disp' }
    ]
  },
  {
    id: 'everyday',
    title: 'Everyday disp',
    children: [
      { id: 'syntax-basics', title: 'Bindings, calls & tests' },
      { id: 'data-records', title: 'Records, options & lists' },
      { id: 'modules', title: 'Hermetic modules' }
    ]
  },
  {
    id: 'trees',
    title: 'One leaf, five rules',
    children: [
      { id: 'tree-shapes', title: 'Everything is a binary tree' },
      { id: 'five-rules', title: 'The five rules & triage' },
      { id: 'ski', title: 'How lambdas become trees' },
      { id: 'hash-consing', title: 'Hash-consing & O(1) equality' }
    ]
  },
  {
    id: 'types',
    title: 'The type system',
    children: [
      { id: 'evaluator-map', title: 'Running code on unknowns' },
      { id: 'dependent-refine', title: 'Refinements & dependent types' },
      { id: 'totality', title: 'Totality & recursion' },
      { id: 'polymorphism', title: 'Polymorphism & opacity' }
    ]
  },
  {
    id: 'proofs-opt',
    title: 'Proofs & verified rewrites',
    children: [
      { id: 'eq-induction', title: 'Equality & induction' },
      { id: 'guards-opt', title: 'Guards & .opt.disp swaps' },
      { id: 'search', title: 'Refutation & search' }
    ]
  },
  {
    id: 'practice',
    title: 'Writing disp & using agents',
    children: [
      { id: 'agent-loop', title: 'The Spec → Agent → Kernel loop' },
      { id: 'trust-checklist', title: 'Trust boundaries & red flags' },
      { id: 'troubleshooting', title: 'When the checker says no' }
    ]
  },
  {
    id: 'landscape',
    title: 'Wider landscape & reference',
    children: [
      { id: 'beyond-basics', title: 'What else runs today' },
      { id: 'whats-open', title: 'What is still open' },
      { id: 'cheatsheet', title: 'Quick reference' },
      { id: 'glossary', title: 'Glossary & further reading' }
    ]
  }
]
