// Vite supplies these virtual sources to each worker. Command line tests
// pass an equivalent map directly.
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
