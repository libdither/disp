import { tokenize } from '../editor/parse.ts'
import { decodeShared, encodeShared } from '../disp/share.ts'

type SharedFile = [name: string, source: string]

export function resolvePath(rel: string, from: string): string {
  if (rel.startsWith('/')) return rel
  const parts = from.split('/').slice(0, -1)
  for (const seg of rel.split('/')) {
    if (seg === '..') parts.pop()
    else if (seg !== '.') parts.push(seg)
  }
  return parts.join('/')
}

function validName(name: string) {
  return name.endsWith('.disp') && name.split('/').every(part => part && part !== '.' && part !== '..' && !part.includes('\\'))
}

/// Only include files reached by an actual use expression. Unrelated tabs stay private.
export function sharedFiles(entry: string, doc: string, files: Record<string, string>): SharedFile[] {
  const root = entry.match(/^\/lib\/(?:tests|share-\d+)\//)?.[0]
  if (!root) return [['shared.disp', doc]]
  const pending = new Map([[entry, doc]])
  for (const [path, source] of pending) {
    if (!/\buse\b/.test(source)) continue
    const tokens = tokenize(source)
    for (let i = 0; i < tokens.length; i++) {
      const t = tokens[i]
      if (t.t !== 'kw' || t.v !== 'use') continue
      const next = tokens[i + 1]
      const arg = next?.t === 'id' && next.v === 'raw' ? tokens[i + 2] : next
      if (arg?.t !== 'str') continue
      const resolved = resolvePath(arg.v, path)
      if (!Object.hasOwn(files, resolved) || pending.has(resolved)) continue
      if (arg.v.startsWith('/') || !resolved.startsWith(root)) throw new Error('Use relative imports within this workspace to share these files.')
      pending.set(resolved, files[resolved])
    }
  }
  return Array.from(pending, ([path, source]) => [path.slice(root.length), source])
}

export async function encodeWorkspace(files: SharedFile[]): Promise<string> {
  if (files.length === 1 && !files[0][0].includes('/')) return encodeShared(files[0][1])
  if (files.some(([name]) => !validName(name))) throw new Error('Shared files need relative .disp names.')
  return 'w' + await encodeShared(JSON.stringify(files))
}

/// The entry is first. Mount the whole group next to /lib/tests so ../std.disp still resolves.
export async function decodeWorkspace(hash: string, existing: Record<string, string>): Promise<SharedFile[] | null> {
  if (!hash.startsWith('w')) return null
  const json = await decodeShared(hash.slice(1))
  if (!json) return null
  let files: SharedFile[]
  try {
    files = JSON.parse(json)
  } catch {
    return null
  }
  if (!Array.isArray(files) || !files.length) return null
  const names = new Set<string>()
  for (const file of files) {
    if (!Array.isArray(file) || file.length !== 2) return null
    const [name, source] = file
    if (typeof name !== 'string' || typeof source !== 'string' || !validName(name) || names.has(name)) return null
    names.add(name)
  }
  let n = 1
  while (files.some(([name, source]) => {
    const path = `/lib/share-${n}/${name}`
    return Object.hasOwn(existing, path) && existing[path] !== source
  })) n++
  return files.map(([name, source]) => [`/lib/share-${n}/${name}`, source])
}
