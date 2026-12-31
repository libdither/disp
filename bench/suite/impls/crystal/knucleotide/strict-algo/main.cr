BASES = "ACGT"

def frequencies(counts, total)
  counts.size.times.to_a.sort_by { |i| {-counts[i], i} }.each do |i|
    key = counts.size == 4 ? BASES[i].to_s : "#{BASES[i // 4]}#{BASES[i % 4]}"
    pct = (200000_i64 * counts[i] + total) // (2 * total)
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
    line.strip.each_char { |base| dna << BASES.index(base.upcase).not_nil!.to_u8 }
  end
end
single = Array.new(4, 0)
pairs = Array.new(16, 0)
dna.each_with_index do |base, i|
  single[base] += 1
  pairs[dna[i - 1] * 4 + base] += 1 if i > 0
end
frequencies(single, {1, dna.size}.max)
frequencies(pairs, {1, dna.size - 1}.max)

%w(GGT GGTA GGTATT GGTATTTTAATT GGTATTTTAATTTATAGT).each do |query|
  mask = (1_u64 << (2 * query.size)) - 1_u64
  counts = Hash(UInt64, Int32).new(0)
  key = 0_u64
  dna.each_with_index do |base, i|
    key = ((key << 2) | base.to_u64) & mask
    counts[key] += 1 if i >= query.size - 1
  end
  target = 0_u64
  query.each_char { |c| target = (target << 2) | BASES.index(c).not_nil!.to_u64 }
  puts "#{counts[target]}\t#{query}"
end
