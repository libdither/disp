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
]

def count_variants(sequence)
  codes = Array.new(256, -1)
  "acgt".each_char_with_index { |c, i| codes[c.ord] = codes[c.upcase.ord] = i }
  lookup = Array.new(65536, -1)
  {"agggtaaa", "tttaccct"}.each_with_index do |pattern, direction|
    key = 0
    pattern.each_byte { |b| key = (key << 2) | codes[b] }
    lookup[key] = 0
    8.times do |i|
      (1..3).each do |change|
        lookup[key ^ (change << (2 * (7 - i)))] = direction == 0 ? i + 1 : 8 - i
      end
    end
  end

  counts = Array.new(9, 0)
  available = Array.new(9, 0)
  window = valid = 0
  sequence.each_with_index do |b, i|
    code = codes[b]
    if code < 0
      valid = 0
      next
    end
    window = ((window << 2) | code) & 0xffff
    valid += 1
    id = lookup[window]
    if valid >= 8 && id >= 0 && i - 7 >= available[id]
      counts[id] += 1
      available[id] = i + 1
    end
  end
  VARIANTS.each_with_index { |name, i| puts "#{name} #{counts[i]}" }
end

def substitute(src, dst, patterns, replacement)
  width = patterns.first.bytesize
  i = j = 0
  while i < src.size
    if width <= src.size - i && patterns.any? { |s| src[i, width] == s.to_slice }
      dst[j, replacement.bytesize].copy_from(replacement.to_slice)
      i += width
      j += replacement.bytesize
    else
      dst[j] = src[i]
      i += 1
      j += 1
    end
  end
  dst[0, j]
end

def collapse(src, dst, opening, closing, replacement, min_size)
  i = j = 0
  while i < src.size
    if src[i] == opening.ord
      stop = i + 1
      while stop < src.size && src[stop] != closing.ord
        stop += 1
      end
      if stop == src.size
        dst[j, src.size - i].copy_from(src[i..])
        j += src.size - i
        break
      elsif stop - i - 1 >= min_size
        dst[j] = replacement.ord.to_u8
        j += 1
        i = stop + 1
        next
      end
    end
    dst[j] = src[i]
    i += 1
    j += 1
  end
  dst[0, j]
end

raw = STDIN.gets_to_end.to_slice
# Only the third pass can expand the input, from two bytes to three.
capacity = {raw.size.to_i64 * 3 // 2, Int32::MAX}.min
a = Bytes.new(capacity)
i = length = 0
while i < raw.size
  if raw[i] == '>'.ord
    if stop = raw.index(10_u8, i)
      i = stop + 1
      next
    end
  end
  if raw[i] != 10
    a[length] = raw[i]
    length += 1
  end
  i += 1
end
seq = a[0, length]
count_variants(seq)
b = Bytes.new(capacity)
seq = substitute(seq, b, %w(tHaN tHat), "<4>")
seq = substitute(seq, a, %w(aND caN HaD HaS WaS), "<3>")
seq = substitute(seq, b, %w(aN aS at BY), "<2>")
seq = collapse(seq, a, '<', '>', '|', 0)
seq = collapse(seq, b, '|', '|', '-', 1)
puts "\n#{raw.size}\n#{length}\n#{seq.size}"
