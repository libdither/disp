# frozen_string_literal: true

IM = 139_968
IM_F = 139_968.0
IA = 3_877
IC = 29_573
LINE_LEN = 60

ALU = (
  "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" \
  "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" \
  "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" \
  "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
).b

ALU_EXT = (ALU + ALU.byteslice(0, LINE_LEN)).freeze

def make_cumulative(entries)
  chars = []
  probs = []
  cum = 0.0
  last = entries.length - 1
  entries.each_with_index do |(ch, p), i|
    chars << ch.ord
    cum += p
    probs << (i == last ? 2.0 : cum)
  end
  [chars.freeze, probs.freeze]
end

IUB_CHARS, IUB_PROBS = make_cumulative([
  ["a", 0.27],
  ["c", 0.12],
  ["g", 0.12],
  ["t", 0.27],
  ["B", 0.02],
  ["D", 0.02],
  ["H", 0.02],
  ["K", 0.02],
  ["M", 0.02],
  ["N", 0.02],
  ["R", 0.02],
  ["S", 0.02],
  ["V", 0.02],
  ["W", 0.02],
  ["Y", 0.02],
])

HS_CHARS, HS_PROBS = make_cumulative([
  ["a", 0.3029549426680],
  ["c", 0.1979883004921],
  ["g", 0.1975473066391],
  ["t", 0.3015094502008],
])

def write_repeat(out, count)
  alu_len = ALU.bytesize
  apos = 0
  rem = count
  while rem > 0
    m = rem >= LINE_LEN ? LINE_LEN : rem
    out << ALU_EXT.byteslice(apos, m) << "\n"
    apos += m
    apos -= alu_len if apos >= alu_len
    rem -= m
  end
end

def write_random(out, chars, probs, count, seed)
  s = seed
  rem = count
  line = String.new("\0" * (LINE_LEN + 1), encoding: Encoding::BINARY)
  while rem > 0
    m = rem >= LINE_LEN ? LINE_LEN : rem
    i = 0
    while i < m
      s = (s * IA + IC) % IM
      r = s / IM_F
      j = 0
      j += 1 while r >= probs[j]
      line.setbyte(i, chars[j])
      i += 1
    end
    line.setbyte(m, 10)
    if m == LINE_LEN
      out << line
    else
      out << line.byteslice(0, m + 1)
    end
    rem -= m
  end
  s
end

def solve(n)
  c1 = 2 * n
  c2 = 3 * n
  c3 = 5 * n
  est = 128 + c1 + c2 + c3 + (c1 + c2 + c3) / LINE_LEN + 16
  out = String.new(capacity: est, encoding: Encoding::BINARY)

  out << ">ONE Homo sapiens alu\n"
  write_repeat(out, c1)

  out << ">TWO IUB ambiguity codes\n"
  seed = write_random(out, IUB_CHARS, IUB_PROBS, c2, 42)

  out << ">THREE Homo sapiens frequency\n"
  write_random(out, HS_CHARS, HS_PROBS, c3, seed)

  out
end

n = (ARGV[0] && !ARGV[0].strip.empty?) ? ARGV[0].to_i : 1000
$stdout.binmode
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
