// node:fs shim for the in-browser disp compiler: a read-only virtual
// filesystem preloaded with the entire disp library (lib/**/*.disp), IDEAS.disp
// (the stream of all trees, which the claim tests use), and the archived live kernel (archive/live-kernel/**/*.disp — the site's examples
// and learn-page snippets still teach it), bundled as raw strings at build
// time. The elaborator's module loader (modscan.ts) only ever calls
// readFileSync on `use`d module paths, which resolve to '/lib/...' or
// '/archive/...' under the virtual root (the playground buffer itself is
// passed to parseProgram as source text, never read from disk).

// (__site_example_* are transient files validate-examples.mts writes into
// lib/tests/ while it runs — never part of the library, and letting them into
// the vfs would skew the kernel-snapshot lib hash whenever validation overlaps
// a dev session or build.)
//
// `import.meta.glob` is a compile-time Vite transform, so the call must stay
// syntactically literal (aliasing it to a variable defeats the transform and
// ships an empty vfs). Under plain node (scripts/smoke.mts via tsx) the call
// throws — caught below — and nothing aliases node:fs here anyway, so the
// elaborator reads the real repo lib/ while the vfs just stays empty.
let modules: Record<string, string> = {}
try {
  modules = import.meta.glob(
    ['../../../../../core/**/*.disp', '../../../../../core/*.lock.json', '../../../../../lib/**/*.disp', '../../../../../IDEAS.disp', '../../../../../archive/live-kernel/**/*.disp', '!**/__site_example_*'],
    {
      query: '?raw',
      import: 'default',
      eager: true
    }
  ) as Record<string, string>
} catch {
  /* not under Vite */
}

export const vfs = new Map<string, string>()
for (const [key, text] of Object.entries(modules)) {
  // '../../../../../lib/surface.disp'                 -> '/lib/surface.disp'
  // '../../../../../archive/live-kernel/std/nat.disp' -> '/archive/live-kernel/std/nat.disp'
  const rooted = key.replace(/^(\.\.\/)+/, '/')
  vfs.set(rooted, text)
}

export function readFileSync(path: string, _enc?: unknown): string {
  const p = path.startsWith('/') ? path : '/' + path
  const hit = vfs.get(p)
  if (hit !== undefined) return hit
  throw new Error(`ENOENT: no such file in the playground's virtual filesystem: ${p}`)
}

export function existsSync(path: string): boolean {
  const p = path.startsWith('/') ? path : '/' + path
  return vfs.has(p)
}

export function statSync(path: string): { isFile: () => boolean; isDirectory: () => boolean; mtimeMs: number; size: number } {
  const p = path.startsWith('/') ? path : '/' + path
  const hit = vfs.get(p)
  if (hit !== undefined) {
    return { isFile: () => true, isDirectory: () => false, mtimeMs: 0, size: hit.length }
  }
  const prefix = p.endsWith('/') ? p : p + '/'
  for (const k of vfs.keys()) {
    if (k.startsWith(prefix)) return { isFile: () => false, isDirectory: () => true, mtimeMs: 0, size: 0 }
  }
  throw new Error(`ENOENT: no such file or directory in VFS: ${p}`)
}

export function readdirSync(path: string): string[] {
  const p = (path.startsWith('/') ? path : '/' + path).replace(/\/$/, '')
  const prefix = p + '/'
  const seen = new Set<string>()
  for (const k of vfs.keys()) {
    if (!k.startsWith(prefix)) continue
    const rest = k.slice(prefix.length)
    const seg = rest.split('/')[0]
    if (seg) seen.add(seg)
  }
  return [...seen]
}

export function mkdirSync(_path: string, _opts?: unknown): void {}
export function writeFileSync(_path: string, _data: unknown, _enc?: unknown): void {}
export function renameSync(_from: string, _to: string): void {}
export function unlinkSync(_path: string): void {}

export default { readFileSync, existsSync, statSync, readdirSync, mkdirSync, writeFileSync, renameSync, unlinkSync }
