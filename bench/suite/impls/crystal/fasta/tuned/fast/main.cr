ALU = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" \
      "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" \
      "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" \
      "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

def random_sequence(count, seed, bases, odds)
  table = Bytes.new(139968)
  total = 0.0
  index = 0
  odds.each_with_index do |p, i|
    total += p
    while index < table.size && index / 139968.0 < total
      table[index] = bases.byte_at(i)
      index += 1
    end
  end
  lookup = table.to_unsafe
  buffer = Bytes.new(61 * 1024)
  until count.zero?
    used = 0
    1024.times do
      width = {60_i64, count}.min
      width.times do
        seed = (seed * 3877 + 29573) % 139968
        buffer[used] = lookup[seed]
        used += 1
      end
      buffer[used] = 10
      used += 1
      count -= width
      break if count.zero?
    end
    STDOUT.write(buffer[0, used])
  end
  seed
end

n = (ARGV[0]? || "1000").to_i64
STDOUT.sync = false
puts ">ONE Homo sapiens alu"
repeat = (ALU + ALU).to_slice
remaining = n * 2
offset = 0
while remaining > 0
  width = {60_i64, remaining}.min
  STDOUT.write(repeat[offset, width])
  puts
  offset = (offset + width) % ALU.bytesize
  remaining -= width
end
puts ">TWO IUB ambiguity codes"
seed = random_sequence(n * 3, 42, "acgtBDHKMNRSVWY", [0.27, 0.12, 0.12, 0.27] + [0.02] * 11)
puts ">THREE Homo sapiens frequency"
random_sequence(n * 5, seed, "acgt", [0.302954942668, 0.1979883004921, 0.1975473066391, 0.3015094502008])
