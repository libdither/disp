ALU = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" \
      "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" \
      "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" \
      "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

def emit(n, &)
  n.times do |i|
    STDOUT.write_byte(yield i)
    puts if i % 60 == 59 || i == n - 1
  end
end

def random(n, seed, bases, odds)
  emit(n) do
    seed = (seed * 3877 + 29573) % 139968
    r = seed / 139968.0
    bases.byte_at(odds.index { |p| (r -= p) < 0 } || bases.size - 1)
  end
  seed
end

n = (ARGV[0]? || "1000").to_i64
puts ">ONE Homo sapiens alu"
emit(n * 2) { |i| ALU.byte_at(i % ALU.size) }
puts ">TWO IUB ambiguity codes"
seed = random(n * 3, 42, "acgtBDHKMNRSVWY", [0.27, 0.12, 0.12, 0.27] + [0.02] * 11)
puts ">THREE Homo sapiens frequency"
random(n * 5, seed, "acgt", [0.302954942668, 0.1979883004921, 0.1975473066391])
