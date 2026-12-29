# frozen_string_literal: true

VARIANTS = [
  "agggtaaa|tttaccct",
  "[cgt]gggtaaa|tttaccc[acg]",
  "a[act]ggtaaa|tttacc[agt]t",
  "ag[act]gtaaa|tttac[agt]ct",
  "agg[act]taaa|ttta[agt]cct",
  "aggg[acg]aaa|ttt[cgt]ccct",
  "agggt[cgt]aa|tt[acg]accct",
  "agggta[cgt]a|t[acg]taccct",
  "agggtaa[cgt]|[acg]ttaccct",
].freeze

BASE_ID = Array.new(256, 0)
BASE_ID[65] = BASE_ID[97] = 1
BASE_ID[67] = BASE_ID[99] = 2
BASE_ID[71] = BASE_ID[103] = 3
BASE_ID[84] = BASE_ID[116] = 4
BASE_ID.freeze

def pack3(arr)
  acc = 0
  arr.each { |v| acc = (acc << 3) | v }
  acc
end

WIN_MASK = (1 << 24) - 1
LO12_MASK = (1 << 12) - 1
FWD_STEM = pack3([1, 3, 3, 3, 4, 1, 1, 1])
REV_STEM = pack3([4, 4, 4, 1, 2, 2, 2, 4])

M_P0 = WIN_MASK & ~(7 << 21)
M_P1 = WIN_MASK & ~(7 << 18)
M_P2 = WIN_MASK & ~(7 << 15)
M_P3 = WIN_MASK & ~(7 << 12)
M_P4 = WIN_MASK & ~(7 << 9)
M_P5 = WIN_MASK & ~(7 << 6)
M_P6 = WIN_MASK & ~(7 << 3)
M_P7 = WIN_MASK & ~7

def strip_fasta(data)
  n = data.bytesize
  out = String.new(capacity: n, encoding: Encoding::BINARY)
  pos = 0
  gt_str = ">".b
  nl_str = "\n".b
  while pos < n
    gt = data.index(gt_str, pos)
    if gt.nil?
      chunk = data.byteslice(pos, n - pos)
      chunk.delete!(nl_str)
      out << chunk
      break
    end
    if gt > pos
      chunk = data.byteslice(pos, gt - pos)
      chunk.delete!(nl_str)
      out << chunk
    end
    nl = data.index(nl_str, gt + 1)
    if nl.nil?
      out << gt_str
      pos = gt + 1
    else
      pos = nl + 1
    end
  end
  out
end

def count_variants(seq)
  counts = Array.new(9, 0)
  next_allowed = Array.new(9, 0)
  base_id = BASE_ID
  n = seq.bytesize
  win = 0
  ok = 0
  i = 0

  while i < n
    bid = base_id[seq.getbyte(i)]
    if bid == 0
      win = 0
      ok = 0
      i += 1
      next
    end
    win = ((win << 3) | bid) & WIN_MASK
    ok += 1
    if ok >= 8
      df = win ^ FWD_STEM
      if (df & LO12_MASK) == 0 || (df >> 12) == 0
        v = if df == 0 then 0
            elsif (df & M_P0) == 0 then 1
            elsif (df & M_P1) == 0 then 2
            elsif (df & M_P2) == 0 then 3
            elsif (df & M_P3) == 0 then 4
            elsif (df & M_P4) == 0 then 5
            elsif (df & M_P5) == 0 then 6
            elsif (df & M_P6) == 0 then 7
            elsif (df & M_P7) == 0 then 8
            else -1
            end
        if v >= 0 && i - 7 >= next_allowed[v]
          counts[v] += 1
          next_allowed[v] = i + 1
        end
      end

      dr = win ^ REV_STEM
      if (dr & LO12_MASK) == 0 || (dr >> 12) == 0
        v = if dr == 0 then 0
            elsif (dr & M_P7) == 0 then 1
            elsif (dr & M_P6) == 0 then 2
            elsif (dr & M_P5) == 0 then 3
            elsif (dr & M_P4) == 0 then 4
            elsif (dr & M_P3) == 0 then 5
            elsif (dr & M_P2) == 0 then 6
            elsif (dr & M_P1) == 0 then 7
            elsif (dr & M_P0) == 0 then 8
            else -1
            end
        if v >= 0 && i - 7 >= next_allowed[v]
          counts[v] += 1
          next_allowed[v] = i + 1
        end
      end
    end
    i += 1
  end
  counts
end

def sub1(src)
  # tHa[Nt] -> <4>
  n = src.bytesize
  out = String.new(capacity: n, encoding: Encoding::BINARY)
  pos = 0
  pat = "tHa".b
  rep = "<4>".b
  while pos < n
    idx = src.index(pat, pos)
    if idx.nil?
      out << src.byteslice(pos, n - pos)
      break
    end
    if idx + 3 < n && (src.getbyte(idx + 3) == 78 || src.getbyte(idx + 3) == 116)
      out << src.byteslice(pos, idx - pos) << rep
      pos = idx + 4
    else
      out << src.byteslice(pos, idx - pos + 1)
      pos = idx + 1
    end
  end
  out
end

def sub2(src)
  # aND|caN|Ha[DS]|WaS -> <3>
  n = src.bytesize
  out = String.new(capacity: n, encoding: Encoding::BINARY)
  i = 0
  last = 0
  end3 = n - 2
  rep = "<3>".b
  while i < end3
    c0 = src.getbyte(i)
    if (c0 == 97 && src.getbyte(i + 1) == 78 && src.getbyte(i + 2) == 68) ||
       (c0 == 99 && src.getbyte(i + 1) == 97 && src.getbyte(i + 2) == 78) ||
       (c0 == 72 && src.getbyte(i + 1) == 97 && (src.getbyte(i + 2) == 68 || src.getbyte(i + 2) == 83)) ||
       (c0 == 87 && src.getbyte(i + 1) == 97 && src.getbyte(i + 2) == 83)
      out << src.byteslice(last, i - last) << rep
      i += 3
      last = i
    else
      i += 1
    end
  end
  out << src.byteslice(last, n - last) if last < n
  out
end

def sub3(src)
  # a[NSt]|BY -> <2>
  n = src.bytesize
  out = String.new(capacity: n + (n >> 1), encoding: Encoding::BINARY)
  i = 0
  last = 0
  end2 = n - 1
  rep = "<2>".b
  while i < end2
    c0 = src.getbyte(i)
    if (c0 == 97 && (c1 = src.getbyte(i + 1); c1 == 78 || c1 == 83 || c1 == 116)) ||
       (c0 == 66 && src.getbyte(i + 1) == 89)
      out << src.byteslice(last, i - last) << rep
      i += 2
      last = i
    else
      i += 1
    end
  end
  out << src.byteslice(last, n - last) if last < n
  out
end

def sub4(src)
  # <[^>]*> -> |
  n = src.bytesize
  out = String.new(capacity: n, encoding: Encoding::BINARY)
  pos = 0
  lt = "<".b
  gt = ">".b
  while pos < n
    idx = src.index(lt, pos)
    if idx.nil?
      out << src.byteslice(pos, n - pos)
      break
    end
    end_idx = src.index(gt, idx + 1)
    if end_idx.nil?
      out << src.byteslice(pos, n - pos)
      break
    end
    out << src.byteslice(pos, idx - pos) << 124
    pos = end_idx + 1
  end
  out
end

def sub5(src)
  # \|[^|][^|]*\| -> -
  n = src.bytesize
  out = String.new(capacity: n, encoding: Encoding::BINARY)
  pos = 0
  bar = "|".b
  while pos < n
    idx = src.index(bar, pos)
    if idx.nil?
      out << src.byteslice(pos, n - pos)
      break
    end
    if idx + 1 < n && src.getbyte(idx + 1) != 124
      end_idx = src.index(bar, idx + 2)
      unless end_idx.nil?
        out << src.byteslice(pos, idx - pos) << 45
        pos = end_idx + 1
        next
      end
    end
    out << src.byteslice(pos, idx - pos + 1)
    pos = idx + 1
  end
  out
end

def solve(data)
  ilen = data.bytesize
  seq = strip_fasta(data)
  clen = seq.bytesize
  counts = count_variants(seq)
  s = sub5(sub4(sub3(sub2(sub1(seq)))))
  flen = s.bytesize

  out = Array.new(9) { |v| "#{VARIANTS[v]} #{counts[v]}\n" }
  out << "\n#{ilen}\n#{clen}\n#{flen}\n"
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
