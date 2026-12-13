/// 1-based source extent of a parsed token, AST node, or lowered IR node.
export interface Span {
  line: number
  col: number
  endLine: number
  endCol: number
  source?: string
}

const spans = new WeakMap<object, Span>()

/// Record a source span for a token, AST node, or IR node (returns the node).
export function attachSpan<T extends object>(node: T, span: Span | undefined): T {
  if (span) spans.set(node, span)
  return node
}

/// Read a node's recorded source span, if any.
export function spanOf(node: object | null | undefined): Span | undefined {
  return node != null ? spans.get(node) : undefined
}
