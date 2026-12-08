// Minimal node:zlib shim for in-browser compiler bundle (GraphStore disk gzip is Node-only).

export function gzipSync(buf: Uint8Array): Uint8Array {
  return buf
}

export function gunzipSync(buf: Uint8Array): Uint8Array {
  return buf
}

export default { gzipSync, gunzipSync }
