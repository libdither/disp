// Synchronous pure-TypeScript SHA-256 shim for the in-browser Disp compiler
// (matches Node's `node:crypto` `createHash('sha256')` bit-for-bit so pinned
// kernel provenance checks against `core/kernel.lock.json` work in browsers).

import { createSha256Hash, type Sha256Hash } from '../../../../../src/core/sha256.ts'

export function createHash(_alg: string): Sha256Hash {
  return createSha256Hash()
}

export default { createHash }
