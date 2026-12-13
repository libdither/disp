// This image is a native pack_elf_dag stream of shared trees, including the compiler itself.
import type { RustEagerBrowserSession } from './rust-eager-browser.ts'

export interface RestoreStats {
  entries: number
  nodes: number
}

export class SnapshotStaleError extends Error {}

// ---- vfs content hash ------------------------------------------------------
// Shared by the builder (stamps it) and the worker (compares against its own
// bundled vfs) so "the snapshot matches the library the browser will serve"
// is one implementation.
export async function vfsHash(vfs: Map<string, string>): Promise<string> {
  const paths = [...vfs.keys()].sort()
  const enc = new TextEncoder()
  const parts: Uint8Array[] = []
  for (const p of paths) {
    parts.push(enc.encode(p), new Uint8Array([0]), enc.encode(vfs.get(p)!), new Uint8Array([0]))
  }
  let len = 0
  for (const b of parts) len += b.length
  const all = new Uint8Array(len)
  let off = 0
  for (const b of parts) {
    all.set(b, off)
    off += b.length
  }
  const digest = await globalThis.crypto.subtle.digest('SHA-256', all)
  return [...new Uint8Array(digest)].map((b) => b.toString(16).padStart(2, '0')).join('')
}

export interface CompilerImage {
  words: DataView
  roots: number[]
  vfs: string
}

export async function readImage(bytes: Uint8Array): Promise<CompilerImage> {
  const end = bytes.indexOf(10)
  if (end < 0 || end > 2048) throw new Error('missing compiler header')
  const header = JSON.parse(new TextDecoder().decode(bytes.subarray(0, end)))
  const { roots, vfs, version, sha256 } = header
  if (version !== 2 || !Array.isArray(roots) || roots.length !== 9) throw new Error('unknown compiler image')
  const stream = new Blob([bytes.slice(end + 1)]).stream().pipeThrough(new DecompressionStream('gzip'))
  const raw = await new Response(stream).arrayBuffer()
  const digest = await crypto.subtle.digest('SHA-256', raw)
  const hash = [...new Uint8Array(digest)].map((x) => x.toString(16).padStart(2, '0')).join('')
  if (hash !== sha256 || raw.byteLength % 8 !== 0 ||
      roots.some((i) => !Number.isInteger(i) || i < 1 || i >= 3 + raw.byteLength / 8))
    throw new Error('corrupt compiler image')
  return { roots, vfs, words: new DataView(raw) }
}

export function restoreTrees(session: RustEagerBrowserSession, { words, roots }: CompilerImage): number[] {
  const ids = new Uint32Array(3 + words.byteLength / 8)
  ids[1] = session.leaf()
  ids[2] = session.stem(ids[1])
  for (let at = 0, i = 3; at < words.byteLength; at += 8, i++) {
    const lo = words.getUint32(at, true)
    const hi = words.getUint32(at + 4, true)
    const tag = lo & 3
    const x = (lo >>> 2) + (hi & 1) * 0x40000000
    const y = hi >>> 1
    if (!x || x >= i || y >= i || (tag === 1 ? y !== 0 : tag !== 2 || !y))
      throw new Error('invalid compiler tree reference')
    ids[i] = tag === 1 ? session.stem(ids[x]) : session.fork(ids[x], ids[y])
  }
  return roots.map((i) => ids[i])
}
