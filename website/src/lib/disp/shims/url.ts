// Minimal node:url shim for the in-browser disp compiler worker.

export function fileURLToPath(url: string | URL): string {
  const raw = typeof url === 'string' ? url : url.href
  if (raw.startsWith('file://')) return decodeURIComponent(raw.slice('file://'.length))
  try {
    return decodeURIComponent(new URL(raw).pathname)
  } catch {
    return raw.startsWith('/') ? raw : '/' + raw
  }
}

export default { fileURLToPath }
