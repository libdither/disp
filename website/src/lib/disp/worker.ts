// The disp compiler worker: hosts the elaborator + rust-eager WASM session off
// the main thread. The compiler's driver expects a node-ish `process` global
// (cwd for module resolution, env for feature flags), so shim it BEFORE the
// compiler modules load — hence the dynamic import of the runner.

;(globalThis as unknown as { process: unknown }).process ??= {
  env: { DISP_VERIFY_CACHE: '0' },
  cwd: () => '/',
  argv: [] as string[]
}

import type { WorkerRequest, WorkerResponse, ItemEvent } from './protocol.ts'
import type { DispRunner } from './runner.ts'

let runner: DispRunner | null = null
// the shipped kernel snapshot, kept for re-restores after 'reset'
let snapBytes: Uint8Array | null = null
let snapUrl: string | null = null
let snapPending: { url: string; promise: Promise<Uint8Array> } | null = null

function fetchSnapshot(url: string): Promise<Uint8Array> {
  if (snapBytes && snapUrl === url) return Promise.resolve(snapBytes)
  if (snapPending && snapPending.url === url) return snapPending.promise
  const promise = fetch(url).then(async (r) => {
    if (!r.ok) throw new Error(`no kernel snapshot at ${url}: ${r.status}`)
    const bytes = new Uint8Array(await r.arrayBuffer())
    snapBytes = bytes
    snapUrl = url
    return bytes
  })
  snapPending = { url, promise }
  promise.catch(() => {
    if (snapPending?.promise === promise) snapPending = null
  })
  return promise
}

const post = (msg: WorkerResponse) => (self as unknown as Worker).postMessage(msg)

self.onmessage = async (e: MessageEvent<WorkerRequest>) => {
  const msg = e.data
  try {
    switch (msg.type) {
      case 'init': {
        // Kick off kernel.snap download immediately in parallel with runner.ts + rust_eager.wasm
        if (msg.snapshotUrl) void fetchSnapshot(msg.snapshotUrl).catch(() => {})
        const [{ DispRunner }, bytes] = await Promise.all([
          import('./runner.ts'),
          fetch(msg.wasmUrl).then((r) => {
            if (!r.ok) throw new Error(`failed to fetch ${msg.wasmUrl}: ${r.status}`)
            return r.arrayBuffer()
          })
        ])
        runner = new DispRunner(bytes)
        post({ type: 'ready', id: msg.id })
        break
      }
      case 'restore': {
        if (!runner) throw new Error('worker not initialized')
        const bytes = await fetchSnapshot(msg.snapshotUrl)
        await runner.restoreSnapshot(bytes)
        post({ type: 'ready', id: msg.id })
        break
      }
      case 'run': {
        if (!runner) throw new Error('worker not initialized')
        const onItem = (ev: ItemEvent) => post(ev)
        const outcome = runner.run(msg.source, msg.path, msg.wantDefPretty ?? false, onItem, msg.verifyTypes ?? false)
        post({ type: 'result', id: msg.id, outcome })
        break
      }
      case 'eval': {
        if (!runner) throw new Error('worker not initialized')
        const onItem = (ev: ItemEvent) => post(ev)
        const outcome = runner.evalExpr(msg.context, msg.expr, onItem, msg.path, msg.wantDefPretty ?? false)
        post({ type: 'result', id: msg.id, outcome })
        break
      }
      case 'render': {
        if (!runner) throw new Error('worker not initialized')
        const node = runner.renderValue(msg.handle, msg.budget, msg.rawRoot ?? false)
        post({ type: 'rendered', id: msg.id, node })
        break
      }
      case 'raw': {
        if (!runner) throw new Error('worker not initialized')
        const tree = runner.rawTree({ handle: msg.handle, name: msg.name }, msg.maxNodes)
        post({ type: 'raw', id: msg.id, tree })
        break
      }
      case 'applySpine': {
        if (!runner) throw new Error('worker not initialized')
        const tree = runner.applySpine({ handle: msg.handle, name: msg.name }, msg.args, msg.maxNodes)
        post({ type: 'raw', id: msg.id, tree })
        break
      }
      case 'ls': {
        if (!runner) throw new Error('worker not initialized')
        post({ type: 'ls', id: msg.id, paths: runner.listFiles() })
        break
      }
      case 'read': {
        if (!runner) throw new Error('worker not initialized')
        post({ type: 'read', id: msg.id, text: runner.readFile(msg.path) })
        break
      }
      case 'write': {
        if (!runner) throw new Error('worker not initialized')
        runner.writeFile(msg.path, msg.text)
        post({ type: 'ready', id: msg.id })
        break
      }
      case 'rm': {
        if (!runner) throw new Error('worker not initialized')
        runner.removeFile(msg.path)
        post({ type: 'ready', id: msg.id })
        break
      }
      case 'def': {
        if (!runner) throw new Error('worker not initialized')
        post({ type: 'def', id: msg.id, site: runner.findDef(msg.name, msg.fromPath, msg.fromText) })
        break
      }
      case 'scope': {
        if (!runner) throw new Error('worker not initialized')
        post({ type: 'scope', id: msg.id, items: runner.scopeItems(msg.fromPath, msg.fromText) })
        break
      }
      case 'graph': {
        if (!runner) throw new Error('worker not initialized')
        const graph = runner.graph(msg.handles, msg.names ?? [], msg.maxNodes)
        ;(self as unknown as Worker).postMessage({ type: 'graph', id: msg.id, graph } satisfies WorkerResponse, [graph.nodes.buffer])
        break
      }
      case 'term': {
        if (!runner) throw new Error('worker not initialized')
        const dump = runner.term(msg)
        ;(self as unknown as Worker).postMessage({ type: 'term', id: msg.id, dump } satisfies WorkerResponse, [dump.graph.nodes.buffer])
        break
      }
      case 'bracket': {
        if (!runner) throw new Error('worker not initialized')
        const dump = runner.bracket(msg)
        ;(self as unknown as Worker).postMessage({ type: 'bracket', id: msg.id, dump } satisfies WorkerResponse, [dump.graph.nodes.buffer])
        break
      }
      case 'synGrammar': {
        if (!runner) throw new Error('worker not initialized')
        post({ type: 'synGrammar', id: msg.id, grammar: runner.synGrammar(msg.name) })
        break
      }
      case 'reset': {
        runner?.reset()
        post({ type: 'ready', id: msg.id })
        break
      }
    }
  } catch (err) {
    post({ type: 'fatal', id: msg.id, error: err instanceof Error ? err.message : String(err) })
  }
}
