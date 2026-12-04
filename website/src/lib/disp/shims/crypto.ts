// Minimal synchronous node:crypto shim for in-browser compiler cache keys.

class SimpleHash {
  private h1 = 0x811c9dc5
  private h2 = 0x01000193

  update(data: string | Uint8Array): this {
    const bytes = typeof data === 'string' ? new TextEncoder().encode(data) : data
    for (let i = 0; i < bytes.length; i++) {
      this.h1 = Math.imul(this.h1 ^ bytes[i], 0x01000193) >>> 0
      this.h2 = Math.imul(this.h2 ^ bytes[i], 0x85ebca6b) >>> 0
    }
    return this
  }

  digest(_encoding?: string): string {
    return this.h1.toString(16).padStart(8, '0') + this.h2.toString(16).padStart(8, '0')
  }
}

export function createHash(_alg: string): SimpleHash {
  return new SimpleHash()
}

export default { createHash }
