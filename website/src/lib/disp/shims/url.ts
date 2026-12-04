// Minimal node:url shim for the in-browser disp compiler worker.

export function fileURLToPath(url: string | URL): string {
  const s = typeof url === 'string' ? url : url.href
  if (s.startsWith('file://')) {
    return decodeURIComponent(s.slice('file://'.length))
  }
  try {
    return decodeURIComponent(new URL(s).pathname)
  } catch {
    return s
  }
}

export default { fileURLToPath }
