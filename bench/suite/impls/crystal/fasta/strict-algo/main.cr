ALU = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" \
      "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" \
      "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" \
      "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

def emit(count, &)
  line = Bytes.new(60)
  count.times do |i|
    line[i % 60] = yield i
    if i % 60 == 59 || i == count - 1
      STDOUT.write(line[0, i % 60 + 1])
      STDOUT.write_byte(10_u8)
    end
  end
end

def random_sequence(count, seed, alphabet, probabilities)
  total = 0.0
  thresholds = probabilities.map { |p| total += p }
  emit(count) do
    seed = (seed * 3877 + 29573) % 139968
    r = seed / 139968.0
    i = 0
    while r >= thresholds[i]
      i += 1
    end
    alphabet.byte_at(i)
  end
  seed
end

n = ARGV[0]?.try(&.to_i64) || 1000_i64
STDOUT.sync = false
puts ">ONE Homo sapiens alu"
emit(2_i64 * n) { |i| ALU.byte_at(i % ALU.bytesize) }
puts ">TWO IUB ambiguity codes"
seed = random_sequence(3_i64 * n, 42, "acgtBDHKMNRSVWY", [0.27, 0.12, 0.12, 0.27] + Array.new(11, 0.02))
puts ">THREE Homo sapiens frequency"
random_sequence(5_i64 * n, seed, "acgt", [0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008])
