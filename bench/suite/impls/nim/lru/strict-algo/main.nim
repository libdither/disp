import std/[os, strutils]

const
  sentinel = 512
  prime = 1099511628211'u64

type Cache = object
  prev, next: array[513, int]
  present: array[512, bool]
  values: array[512, uint64]
  size, evictions: int

proc detach(cache: var Cache, key: int) =
  cache.next[cache.prev[key]] = cache.next[key]
  cache.prev[cache.next[key]] = cache.prev[key]

proc prepend(cache: var Cache, key: int) =
  let first = cache.next[sentinel]
  cache.prev[key] = sentinel
  cache.next[key] = first
  cache.prev[first] = key
  cache.next[sentinel] = key

proc put(cache: var Cache, key: int, value: uint64) =
  if cache.present[key]:
    cache.detach(key)
  elif cache.size == 256:
    let tail = cache.prev[sentinel]
    cache.detach(tail)
    cache.present[tail] = false
    inc cache.evictions
  else:
    inc cache.size
  cache.present[key] = true
  cache.values[key] = value
  cache.prepend(key)

let n = if paramCount() > 0: parseInt(paramStr(1)) else: 2000
var cache: Cache
cache.prev[sentinel] = sentinel
cache.next[sentinel] = sentinel
var state = 0x123456789abcdef0'u64
var checksum = 0xcbf29ce484222325'u64
var hits, misses: int
for step in 0 ..< n:
  state = state * 6364136223846793005'u64 + 1442695040888963407'u64
  let key = int((state shr 16) and 511)
  if (state shr 32) mod 10 < 6:
    if cache.present[key]:
      inc hits
      cache.detach(key)
      cache.prepend(key)
      checksum = (checksum xor cache.values[key]) * prime
    else:
      inc misses
      checksum = (checksum xor uint64(key + 1)) * prime
  else:
    cache.put(key, ((state shr 8) xor uint64(step)) and 0xffffffff'u64)

var key = cache.next[sentinel]
while key != sentinel:
  checksum = (checksum xor ((uint64(key) shl 32) or cache.values[key])) * prime
  key = cache.next[key]
echo hits, " ", misses, " ", cache.evictions, " ", cache.size, " ", checksum.toHex(16).toLowerAscii
