// Minimal node:url shim for the in-browser disp compiler worker.

export function fileURLToPath(url: string | URL): string {
  const raw = typeof url === 'string' ? url : url.href
  if (raw.startsWith('file://')) return decodeURIComponent(raw.slice('file://'.length))
  try {
    const { protocol, pathname } = new URL(raw)
    // The compiler resolves its repo root from import.meta.url. Worker chunks
    // live under the site's asset prefix, while the virtual repo starts at /.
    if (protocol === 'https:' || protocol === 'http:') return pathname.slice(pathname.lastIndexOf('/'))
    return decodeURIComponent(pathname)
  } catch {
    return raw.startsWith('/') ? raw : '/' + raw
  }
}

export default { fileURLToPath }
