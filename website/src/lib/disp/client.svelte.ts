// Main-thread client for the disp compiler worker. One module-level singleton
// so the (expensive) kernel session survives SPA navigation — Learn-page
// examples and the Playground share it.

import { base } from '$app/paths'
import type { WorkerRequest, WorkerResponse, ItemEvent, RunOutcome, ValueNode, RawTree, Graph, TermDump, BracketDump, ScopeItem, SynGrammar } from './protocol.ts'

export type DispStatus =
  | 'cold'
  | 'booting'
  | 'restoring-kernel'
  | 'loading-kernel'
  | 'ready'
  | 'running'
  | 'dead'

// Omit that distributes over the request union (a plain Omit collapses the
// variants and loses their distinct payload keys)
type RequestBody = WorkerRequest extends infer R ? (R extends WorkerRequest ? Omit<R, 'id'> : never) : never

// pending requests resolve with whatever payload their response carries
// (RunOutcome for run/eval, ValueNode for render, a dummy for ready-acks)
type Pending = {
  resolve: (payload: unknown) => void
  reject: (e: Error) => void
}

// The verified core kernel + standard library barrel warmed by "Verify from source"
// (and precompiled into static/kernel.snap).
const KERNEL_PRELUDE = 'open use "../std.disp"\n'

class DispClient {
  #worker: Worker | null = null
  #nextId = 1
  #pending = new Map<number, Pending>()
  #initPromise: Promise<void> | null = null
  #kernelPromise: Promise<RunOutcome> | null = null

  status: DispStatus = $state('cold')
  kernelLoaded = $state(false)
  memBytes = $state(0)
  // live feed of elaboration items (drained by whoever renders progress)
  onItem: ((e: ItemEvent) => void) | null = null

  // module-depth items seen this session; once a successful run has streamed
  // a kernel's worth, the session module cache holds it — later runs are warm
  #moduleItems = 0

  // session generation: tree HANDLES (in ValueNodes) die when the arena is
  // recreated (reset/interrupt). Bumping this invalidates render() calls that
  // captured an older generation, so a stale click can never poke the fresh
  // arena with a dangling handle.
  #gen = 0

  #spawn(): Worker {
    const w = new Worker(new URL('./worker.ts', import.meta.url), { type: 'module' })
    w.onmessage = (e: MessageEvent<WorkerResponse>) => {
      const msg = e.data
      if (msg.type === 'item') {
        if (msg.depth > 0) this.#moduleItems++
        this.onItem?.(msg)
        return
      }
      const p = this.#pending.get(msg.id)
      if (!p) return
      this.#pending.delete(msg.id)
      if (msg.type === 'fatal') p.reject(new Error(msg.error))
      else if (msg.type === 'result') {
        this.memBytes = msg.outcome.memBytes
        if (!msg.outcome.error && this.#moduleItems > 100) this.kernelLoaded = true
        p.resolve(msg.outcome)
      } else if (msg.type === 'rendered') p.resolve(msg.node)
      else if (msg.type === 'raw') p.resolve(msg.tree)
      else if (msg.type === 'ls') p.resolve(msg.paths)
      else if (msg.type === 'read') p.resolve(msg.text)
      else if (msg.type === 'def') p.resolve(msg.site)
      else if (msg.type === 'scope') p.resolve(msg.items)
      else if (msg.type === 'graph') p.resolve(msg.graph)
      else if (msg.type === 'term') p.resolve(msg.dump)
      else if (msg.type === 'bracket') p.resolve(msg.dump)
      else if (msg.type === 'synGrammar') p.resolve(msg.grammar)
      else p.resolve({ ok: true, defs: [], tests: [], elapsedMs: 0, steps: 0, memBytes: 0 })
    }
    w.onerror = (e) => {
      for (const [, p] of this.#pending) p.reject(new Error(`worker error: ${e.message}`))
      this.#pending.clear()
      this.status = 'dead'
    }
    return w
  }

  #request<T = RunOutcome>(msg: RequestBody): Promise<T> {
    const id = this.#nextId++
    return new Promise<T>((resolve, reject) => {
      this.#pending.set(id, { resolve: resolve as (p: unknown) => void, reject })
      this.#worker!.postMessage({ ...msg, id })
    })
  }

  /**
   * Spawn the worker + instantiate the WASM engine, then install the shipped
   * precompiled kernel (static/kernel.snap — seconds, not the ~1-minute
   * self-verification). A missing or stale snapshot downgrades gracefully:
   * the session starts cold and the first kernel-opening run elaborates from
   * source exactly as before.
   */
  init(): Promise<void> {
    if (this.#initPromise) return this.#initPromise
    this.status = 'booting'
    this.#worker = this.#spawn()
    this.#initPromise = (async () => {
      const snapshotUrl = new URL(`${base}/kernel.snap`, location.href).href
      await this.#request({
        type: 'init',
        wasmUrl: new URL(`${base}/rust_eager.wasm`, location.href).href,
        snapshotUrl
      })
      await this.#restore(snapshotUrl)
      this.status = 'ready'
    })()
    const pending = this.#initPromise
    pending.catch(() => {
      if (this.#initPromise === pending) this.status = 'dead'
    })
    return this.#initPromise
  }

  /** Install the precompiled kernel; resolves false when unavailable/stale. */
  async #restore(snapshotUrl = new URL(`${base}/kernel.snap`, location.href).href): Promise<boolean> {
    this.status = 'restoring-kernel'
    try {
      await this.#request({
        type: 'restore',
        snapshotUrl
      })
      this.kernelLoaded = true
      return true
    } catch (e) {
      if (!String(e).includes('Rechecking imports from source')) throw e
      console.warn('[disp] rechecking edited imports:', e)
      return false
    }
  }

  /**
   * Run `open use kernel/prelude` on the session. With the precompiled
   * kernel restored (the default after init) this is a warm cache hit and
   * returns in milliseconds; after `reset({ fromSource: true })` it is the
   * genuine ~1-minute elaborate-and-self-verify, streaming progress through
   * onItem — you are watching the type system check itself.
   */
  loadKernel(): Promise<RunOutcome> {
    if (this.#kernelPromise) return this.#kernelPromise
    this.#kernelPromise = (async () => {
      await this.init()
      this.status = 'loading-kernel'
      try {
        const out = await this.#request({ type: 'run', source: KERNEL_PRELUDE })
        this.kernelLoaded = out.ok
        this.status = 'ready'
        return out
      } catch (e) {
        // the worker's onerror may have flipped us to 'dead' concurrently
        if ((this.status as DispStatus) !== 'dead') this.status = 'ready'
        this.#kernelPromise = null
        throw e
      }
    })()
    return this.#kernelPromise
  }

  async run(source: string, opts?: { wantDefPretty?: boolean; path?: string; verifyTypes?: boolean }): Promise<RunOutcome> {
    await this.init()
    this.status = 'running'
    try {
      return await this.#request({
        type: 'run',
        source,
        path: opts?.path,
        wantDefPretty: opts?.wantDefPretty,
        verifyTypes: opts?.verifyTypes
      })
    } finally {
      if (this.status === 'running') this.status = 'ready'
    }
  }

  async evalExpr(
    context: string,
    expr: string,
    opts?: { wantDefPretty?: boolean; path?: string }
  ): Promise<RunOutcome> {
    await this.init()
    this.status = 'running'
    try {
      return await this.#request({
        type: 'eval',
        context,
        expr,
        path: opts?.path,
        wantDefPretty: opts?.wantDefPretty
      })
    } finally {
      if (this.status === 'running') this.status = 'ready'
    }
  }

  /** List the bundled library files (the worker's virtual filesystem). */
  async ls(): Promise<string[]> {
    await this.init()
    return this.#request<string[]>({ type: 'ls' })
  }

  /** Read a bundled library file; null when absent. */
  async read(path: string): Promise<string | null> {
    await this.init()
    return this.#request<string | null>({ type: 'read', path })
  }

  /** Write into the session library — the file is immediately `use`-able. */
  async write(path: string, text: string): Promise<void> {
    await this.init()
    await this.#request({ type: 'write', path, text })
  }

  /** Remove a file from the session library. */
  async rm(path: string): Promise<void> {
    await this.init()
    await this.#request({ type: 'rm', path })
  }

  /** Where is `name` defined, as seen from fromPath (with its live text)? */
  async def(name: string, fromPath: string, fromText: string): Promise<{ path: string; line: number } | null> {
    await this.init()
    return this.#request<{ path: string; line: number } | null>({ type: 'def', name, fromPath, fromText })
  }

  /** The top-level names the opens of fromText bring into scope. */
  async scope(fromPath: string, fromText: string): Promise<ScopeItem[]> {
    await this.init()
    return this.#request<ScopeItem[]>({ type: 'scope', fromPath, fromText })
  }

  /** Hash-consed structure of trees by handle or in-scope name. null once the session is gone. */
  async graph(spec: { handles?: number[]; names?: string[] }, maxNodes: number): Promise<Graph | null> {
    const gen = this.#gen
    if (!this.#worker) return null
    try {
      const g = await this.#request<Graph>({ type: 'graph', handles: spec.handles ?? [], names: spec.names, maxNodes })
      return gen === this.#gen ? g : null
    } catch {
      return null
    }
  }

  /** Compile an expression (free text, or the member at a line) for stepping. */
  async term(
    spec: { expr?: string; path?: string; text?: string; line?: number; side?: 'lhs' | 'rhs'; value?: number },
    maxNodes: number
  ): Promise<TermDump | null> {
    const gen = this.#gen
    if (!this.#worker) return null
    try {
      const d = await this.#request<TermDump>({ type: 'term', ...spec, maxNodes })
      return gen === this.#gen ? d : null
    } catch {
      return null
    }
  }

  /** Replay bracket abstraction on the same kinds of term, one rewrite per frame. */
  async bracket(
    spec: { expr?: string; path?: string; text?: string; line?: number; side?: 'lhs' | 'rhs' },
    maxNodes: number
  ): Promise<BracketDump | null> {
    const gen = this.#gen
    if (!this.#worker) return null
    try {
      const { expr, path, text, line, side } = spec
      const d = await this.#request<BracketDump>({ type: 'bracket', expr, path, text, line, side, maxNodes })
      return gen === this.#gen ? d : null
    } catch {
      return null
    }
  }

  /** The session generation: tree handles from an older one are dead. */
  get generation(): number {
    return this.#gen
  }

  /**
   * Re-render a subtree by handle (click-to-unfold): `rawRoot` skips the
   * nat/string/name decoding at the root, `budget` is a fresh node allowance.
   * Returns null when the session the handle belonged to is gone.
   */
  async render(handle: number, budget: number, rawRoot: boolean): Promise<ValueNode | null> {
    const gen = this.#gen
    if (!this.#worker) return null
    try {
      const node = await this.#request<ValueNode>({ type: 'render', handle, budget, rawRoot })
      return gen === this.#gen ? node : null
    } catch {
      return null
    }
  }

  /**
   * The complete structure of a tree by handle or in-scope name, for the
   * reduction visualizer. null when unbound, over maxNodes, or the session
   * the handle belonged to is gone.
   */
  async raw(spec: { handle?: number; name?: string }, maxNodes: number): Promise<RawTree | null> {
    const gen = this.#gen
    if (!this.#worker) return null
    try {
      const tree = await this.#request<RawTree | null>({ type: 'raw', ...spec, maxNodes })
      return gen === this.#gen ? tree : null
    } catch {
      return null
    }
  }

  /**
   * Engine macro-step: apply an in-scope value to concrete argument trees on
   * the real evaluator, returning the (budgeted) result structure — the
   * visualizer's escape hatch for definitions too large to ship.
   */
  async applySpine(
    spec: { handle?: number; name?: string },
    args: RawTree[],
    maxNodes: number
  ): Promise<RawTree | null> {
    const gen = this.#gen
    if (!this.#worker) return null
    try {
      const tree = await this.#request<RawTree | null>({ type: 'applySpine', ...spec, args, maxNodes })
      return gen === this.#gen ? tree : null
    } catch {
      return null
    }
  }

  #synCache = new Map<string, SynGrammar>()

  /** Decode & cache a carved full-module `Syn` grammar from `/lib/syntax/module_syn.disp`. */
  async synGrammar(name: string): Promise<SynGrammar | null> {
    const cached = this.#synCache.get(name)
    if (cached) return cached
    await this.init()
    const g = await this.#request<SynGrammar | null>({ type: 'synGrammar', name })
    if (g) this.#synCache.set(name, g)
    return g
  }

  /**
   * Soft reset: fresh arena + session. By default the precompiled kernel is
   * re-installed into the fresh session; `fromSource: true` leaves it cold so
   * the next kernel load genuinely re-elaborates and self-verifies from
   * source (the don't-trust-the-snapshot path).
   */
  async reset(opts?: { fromSource?: boolean }): Promise<void> {
    if (!this.#worker) return
    this.#gen++ // all outstanding tree handles die with the arena
    this.#kernelPromise = null
    this.kernelLoaded = false
    this.#moduleItems = 0
    await this.#request({ type: 'reset' })
    if (!opts?.fromSource) await this.#restore()
    this.status = 'ready'
  }

  /** Hard stop: kill the worker mid-run (runaway elaboration), respawn cold. */
  interrupt(): void {
    this.#gen++ // all outstanding tree handles die with the worker
    this.#worker?.terminate()
    for (const [, p] of this.#pending) p.reject(new Error('interrupted'))
    this.#pending.clear()
    this.#worker = null
    this.#initPromise = null
    this.#kernelPromise = null
    this.kernelLoaded = false
    this.#moduleItems = 0
    this.status = 'cold'
  }
}

export const disp = new DispClient()
