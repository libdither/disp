// Hosts the tree imports used by the editor's precompiled WebAssembly modules.
import type { RustEagerBrowserSession } from './rust-eager-browser.ts'

/// Topologically ordered so the root is always the last entry (`dag[dag.length - 1]`).
export type TreeDagNode = 0 | [1, number] | [2, number, number]

export interface TreeConstPayload {
  ternary?: string
  dag?: TreeDagNode[]
}

export type TreeConstEntry = string | TreeConstPayload

export function dumpTreeDag(
  s: RustEagerBrowserSession,
  root: number,
  maxTernaryChars = 256,
): TreeConstPayload {
  const seen = new Map<number, number>()
  const dag: TreeDagNode[] = []
  const ternLen: number[] = []
  const cap = maxTernaryChars + 1

  type Frame = { h: number; stage: 0 | 1; tag?: 1 | 2; a?: number; l?: number; r?: number }
  const stack: Frame[] = [{ h: root, stage: 0 }]
  while (stack.length > 0) {
    const top = stack[stack.length - 1]
    if (seen.has(top.h)) {
      stack.pop()
      continue
    }
    if (top.stage === 0) {
      const c = s.classify(top.h)
      if (c.tag === "leaf") {
        seen.set(top.h, dag.length)
        dag.push(0)
        ternLen.push(1)
        stack.pop()
      } else if (c.tag === "stem") {
        top.stage = 1
        top.tag = 1
        top.a = c.child
        if (!seen.has(c.child)) stack.push({ h: c.child, stage: 0 })
      } else {
        top.stage = 1
        top.tag = 2
        top.l = c.left
        top.r = c.right
        if (!seen.has(c.right)) stack.push({ h: c.right, stage: 0 })
        if (!seen.has(c.left)) stack.push({ h: c.left, stage: 0 })
      }
    } else {
      stack.pop()
      if (seen.has(top.h)) continue
      if (top.tag === 1) {
        const ai = seen.get(top.a!)!
        seen.set(top.h, dag.length)
        dag.push([1, ai])
        ternLen.push(Math.min(cap, 1 + ternLen[ai]))
      } else {
        const li = seen.get(top.l!)!
        const ri = seen.get(top.r!)!
        seen.set(top.h, dag.length)
        dag.push([2, li, ri])
        ternLen.push(Math.min(cap, 1 + ternLen[li] + ternLen[ri]))
      }
    }
  }

  const rootIdx = seen.get(root)!
  if (ternLen[rootIdx] <= maxTernaryChars) {
    const out: string[] = []
    const emit = (idx: number) => {
      const n = dag[idx]
      if (n === 0) out.push("0")
      else if (n[0] === 1) { out.push("1"); emit(n[1]) }
      else { out.push("2"); emit(n[1]); emit(n[2]) }
    }
    emit(rootIdx)
    return { ternary: out.join("") }
  }
  return { dag }
}

/// Reconstruct a tree constant (`ternary` or `dag`) in `s` in $O(|\text{DAG}|)$ time, preserving sharing.
export function loadTreeDag(
  s: RustEagerBrowserSession,
  c: TreeConstPayload,
  leafHandle?: number,
): number {
  const leaf = leafHandle ?? s.leaf()
  if (c.dag && c.dag.length > 0) {
    const nodes: number[] = new Array(c.dag.length)
    for (let i = 0; i < c.dag.length; i++) {
      const n = c.dag[i]
      if (n === 0) nodes[i] = leaf
      else if (n[0] === 1) nodes[i] = s.stem(nodes[n[1]])
      else nodes[i] = s.fork(nodes[n[1]], nodes[n[2]])
    }
    return nodes[nodes.length - 1]
  }
  const t = c.ternary ?? "0"
  const stack: number[] = []
  for (let i = t.length - 1; i >= 0; i--) {
    const ch = t[i]
    if (ch === "0") stack.push(leaf)
    else if (ch === "1") {
      if (stack.length < 1) throw new Error(`loadTreeDag: ternary underflow at ${i}`)
      stack.push(s.stem(stack.pop()!))
    } else if (ch === "2") {
      if (stack.length < 2) throw new Error(`loadTreeDag: ternary underflow at ${i}`)
      const l = stack.pop()!
      const r = stack.pop()!
      stack.push(s.fork(l, r))
    } else {
      throw new Error(`loadTreeDag: bad ternary char '${ch}' at ${i}`)
    }
  }
  if (stack.length !== 1) throw new Error(`loadTreeDag: malformed ternary (stack=${stack.length})`)
  return stack[0]
}

export interface TreeWasmRuntime {
  call(name: string, ...args: number[]): number
  has(name: string): boolean
}

/// Instantiate a Flywheel-compiled tree-op WebAssembly binary directly over the browser reducer.
export function instantiateTreeWasm(
  bytes: Uint8Array | ArrayBuffer,
  tconsts: readonly TreeConstEntry[],
  session: RustEagerBrowserSession,
): TreeWasmRuntime {
  const leafNum = session.leaf()
  const leafH = BigInt(leafNum)
  const constCache = new BigInt64Array(tconsts.length)
  for (let i = 0; i < tconsts.length; i++) {
    const entry = tconsts[i]
    const h =
      typeof entry === "string"
        ? session.loadTernary(entry)
        : loadTreeDag(session, entry, leafNum)
    constCache[i] = BigInt(h)
  }

  const env = {
    t_leaf: (): bigint => leafH,
    t_tag: (h: bigint): bigint => {
      const c = session.classify(Number(h))
      return c.tag === "leaf" ? 0n : c.tag === "stem" ? 1n : 2n
    },
    t_child0: (h: bigint): bigint => {
      const c = session.classify(Number(h))
      if (c.tag === "leaf") return leafH
      return BigInt(c.tag === "stem" ? c.child : c.left)
    },
    t_child1: (h: bigint): bigint => {
      const c = session.classify(Number(h))
      if (c.tag === "fork") return BigInt(c.right)
      if (c.tag === "stem") return BigInt(c.child)
      return leafH
    },
    t_mk_stem: (h: bigint): bigint => BigInt(session.stem(Number(h))),
    t_mk_fork: (l: bigint, r: bigint): bigint => BigInt(session.fork(Number(l), Number(r))),
    t_eq: (a: bigint, b: bigint): bigint => (session.equal(Number(a), Number(b)) ? 1n : 0n),
    t_apply: (f: bigint, x: bigint): bigint => BigInt(session.apply(Number(f), Number(x))),
    t_const: (idx: number): bigint => constCache[Number(idx)],
  }

  const mod = new WebAssembly.Module(bytes as BufferSource)
  const inst = new WebAssembly.Instance(mod, { env })
  const exports = inst.exports as Record<string, (...args: bigint[]) => bigint>

  return {
    has: (name: string) => typeof exports[name] === "function",
    call: (name: string, ...args: number[]): number => {
      const fn = exports[name]
      if (typeof fn !== "function") throw new Error(`tree-wasm: missing export '${name}'`)
      return Number(fn(...args.map(a => BigInt(a))))
    },
  }
}

export async function fetchBytes(url: string | URL) {
  const r = await fetch(url)
  if (!r.ok) throw new Error(`Failed to load ${url}: ${r.status}`)
  return r.arrayBuffer()
}
