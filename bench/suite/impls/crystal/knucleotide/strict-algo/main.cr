BASES = "ACGT"

def frequencies(counts, total : Int64)
  counts.size.times.to_a.sort_by { |i| {-counts[i], i} }.each do |i|
    key = counts.size == 4 ? BASES[i].to_s : "#{BASES[i // 4]}#{BASES[i % 4]}"
    pct = (200000_i64 * counts[i] + total) // (2_i64 * total)
    puts "#{key} #{pct // 1000}.#{(pct % 1000).to_s.rjust(3, '0')}"
  end
  puts
end

dna = [] of UInt8
collecting = false
STDIN.each_line do |line|
  if line.starts_with?('>')
    break if collecting
    collecting = line.starts_with?(">THREE")
  elsif collecting
    line.strip.each_byte do |byte|
      dna << (BASES.index(byte.chr.upcase) || 4).to_u8
    end
  end
end
single = Array.new(4, 0_i64)
pairs = Array.new(16, 0_i64)
dna.each_with_index do |base, i|
  next if base >= 4
  single[base] += 1
  pairs[dna[i - 1] * 4 + base] += 1 if i > 0 && dna[i - 1] < 4
end
frequencies(single, {1_i64, dna.size.to_i64}.max)
frequencies(pairs, {1_i64, dna.size.to_i64 - 1}.max)

%w(GGT GGTA GGTATT GGTATTTTAATT GGTATTTTAATTTATAGT).each do |query|
  mask = (1_u64 << (2 * query.size)) - 1_u64
  counts = Hash(UInt64, Int64).new(0_i64)
  key = 0_u64
  valid = 0
  dna.each do |base|
    if base >= 4
      valid = 0
      next
    end
    valid += 1
    key = ((key << 2) | base.to_u64) & mask
    counts[key] += 1 if valid >= query.size
  end
  target = 0_u64
  query.each_char { |c| target = (target << 2) | BASES.index(c).not_nil!.to_u64 }
  puts "#{counts[target]}\t#{query}"
end
