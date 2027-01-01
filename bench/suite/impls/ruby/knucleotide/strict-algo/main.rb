# frozen_string_literal: true

BASES = %w[A C G T].freeze
QUERIES = %w[GGT GGTA GGTATT GGTATTTTAATT GGTATTTTAATTTATAGT].freeze

BASE_MAP = Array.new(256, 255)
BASE_MAP[65] = BASE_MAP[97] = 0
BASE_MAP[67] = BASE_MAP[99] = 1
BASE_MAP[71] = BASE_MAP[103] = 2
BASE_MAP[84] = BASE_MAP[116] = 3
BASE_MAP.freeze

def extract_three(data)
  len = data.bytesize
  pos = 0
  start = -1

  while pos < len
    idx = data.index(">".b, pos)
    break if idx.nil?

    if idx > 0
      prev = data.getbyte(idx - 1)
      if prev != 10 && prev != 13
        pos = idx + 1
        next
      end
    end
    if idx + 6 <= len && data.byteslice(idx, 6) == ">THREE".b
      nl = data.index("\n".b, idx + 6)
      start = nl.nil? ? len : nl + 1
      break
    end
    pos = idx + 1
  end

  return "".b if start == -1 || start >= len

  end_idx = len
  scan = start
  while scan < len
    idx = data.index(">".b, scan)
    break if idx.nil?

    if idx == start
      end_idx = idx
      break
    end
    prev = data.getbyte(idx - 1)
    if prev == 10 || prev == 13
      end_idx = idx
      break
    end
    scan = idx + 1
  end

  seq = String.new("", capacity: end_idx - start, encoding: Encoding::BINARY)
  i = start
  bmap = BASE_MAP
  while i < end_idx
    code = bmap[data.getbyte(i)]
    seq << code if code != 255
    i += 1
  end
  seq
end

def pack_pattern(pat)
  key = 0
  i = 0
  n = pat.bytesize
  while i < n
    key = (key << 2) | BASE_MAP[pat.getbyte(i)]
    i += 1
  end
  key
end

def count_kmer(seq, k, target)
  n = seq.bytesize
  return 0 if n < k

  mask = (1 << (2 * k)) - 1
  key = 0
  i = 0
  k1 = k - 1
  while i < k1
    key = (key << 2) | seq.getbyte(i)
    i += 1
  end

  counts = Hash.new(0)
  while i < n
    key = ((key << 2) & mask) | seq.getbyte(i)
    counts[key] += 1
    i += 1
  end
  counts[target]
end

def fmt_pct_half_up(cnt, total)
  val = (200_000 * cnt + total) / (2 * total)
  format("%d.%03d", val / 1000, val % 1000)
end

def solve(data)
  seq = extract_three(data)
  n = seq.bytesize

  c1 = [0, 0, 0, 0]
  c2 = Array.new(16, 0)
  if n > 0
    prev = seq.getbyte(0)
    c1[prev] = 1
    i = 1
    while i < n
      cur = seq.getbyte(i)
      c1[cur] += 1
      c2[(prev << 2) | cur] += 1
      prev = cur
      i += 1
    end
  end

  e1 = Array.new(4) { |i| [BASES[i], c1[i]] }
  e1.sort_by! { |k, cnt| [-cnt, k] }

  e2 = []
  4.times do |a|
    4.times do |b|
      e2 << ["#{BASES[a]}#{BASES[b]}", c2[(a << 2) | b]]
    end
  end
  e2.sort_by! { |k, cnt| [-cnt, k] }

  out = []
  denom1 = n > 0 ? n : 1
  e1.each { |k, cnt| out << "#{k} #{fmt_pct_half_up(cnt, denom1)}\n" }
  out << "\n"

  denom2 = n > 1 ? n - 1 : 1
  e2.each { |k, cnt| out << "#{k} #{fmt_pct_half_up(cnt, denom2)}\n" }
  out << "\n"

  QUERIES.each do |q|
    cnt = count_kmer(seq, q.bytesize, pack_pattern(q))
    out << "#{cnt}\t#{q}\n"
  end
  out.join
end

$stdin.binmode
data = $stdin.read || "".b
raw_iters = ENV["BENCH_ITERS"]
iters = raw_iters && !raw_iters.empty? ? (Integer(raw_iters, 10) rescue 0) : 0
if iters > 0
  out = nil
  iters.times do
    t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond)
    out = solve(data)
    dt = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond) - t0
    $stderr.write("ITER_NS #{dt}\n")
  end
  $stdout.write(out)
else
  $stdout.write(solve(data))
end
