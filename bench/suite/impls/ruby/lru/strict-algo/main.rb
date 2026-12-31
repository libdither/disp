# frozen_string_literal: true

MASK64 = (1 << 64) - 1
FNV_OFFSET = 0xCBF29CE484222325
FNV_PRIME = 1_099_511_628_211
LCG_A = 6_364_136_223_846_793_005
LCG_C = 1_442_695_040_888_963_407
CAP = 256
KEY_SPACE = 512
KEY_MASK = 511

def solve(n)
  prev = Array.new(KEY_SPACE, -1)
  nxt = Array.new(KEY_SPACE, -1)
  vals = Array.new(KEY_SPACE, 0)
  present = Array.new(KEY_SPACE, false)

  head = -1
  tail = -1
  size = 0

  state = 0x123456789ABCDEF0
  checksum = FNV_OFFSET
  hits = 0
  misses = 0
  evictions = 0

  step = 0
  while step < n
    state = (state * LCG_A + LCG_C) & MASK64
    op = (state >> 32) % 10
    key = (state >> 16) & KEY_MASK

    if op < 6
      if present[key]
        if key != head
          p = prev[key]
          nx = nxt[key]
          nxt[p] = nx if p != -1
          if nx != -1
            prev[nx] = p
          else
            tail = p
          end
          prev[key] = -1
          nxt[key] = head
          prev[head] = key if head != -1
          head = key
        end
        hits += 1
        checksum = ((checksum ^ vals[key]) * FNV_PRIME) & MASK64
      else
        misses += 1
        checksum = ((checksum ^ (key + 1)) * FNV_PRIME) & MASK64
      end
    else
      val = ((state >> 8) ^ step) & 0xFFFFFFFF
      if present[key]
        vals[key] = val
        if key != head
          p = prev[key]
          nx = nxt[key]
          nxt[p] = nx if p != -1
          if nx != -1
            prev[nx] = p
          else
            tail = p
          end
          prev[key] = -1
          nxt[key] = head
          prev[head] = key if head != -1
          head = key
        end
      else
        if size == CAP
          old = tail
          present[old] = false
          p = prev[old]
          tail = p
          if p != -1
            nxt[p] = -1
          else
            head = -1
          end
          prev[old] = -1
          nxt[old] = -1
          size -= 1
          evictions += 1
        end
        present[key] = true
        vals[key] = val
        prev[key] = -1
        nxt[key] = head
        if head != -1
          prev[head] = key
        else
          tail = key
        end
        head = key
        size += 1
      end
    end
    step += 1
  end

  cur = head
  while cur != -1
    mixed = ((cur << 32) | vals[cur]) & MASK64
    checksum = ((checksum ^ mixed) * FNV_PRIME) & MASK64
    cur = nxt[cur]
  end

  format("%d %d %d %d %016x\n", hits, misses, evictions, size, checksum)
end

n = (ARGV[0] && !ARGV[0].strip.empty?) ? ARGV[0].to_i : 2000
raw_iters = ENV["BENCH_ITERS"]
iters = raw_iters && !raw_iters.empty? ? (Integer(raw_iters, 10) rescue 0) : 0
if iters > 0
  out = nil
  iters.times do
    t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond)
    out = solve(n)
    dt = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond) - t0
    $stderr.write("ITER_NS #{dt}\n")
  end
  $stdout.write(out)
else
  $stdout.write(solve(n))
end
