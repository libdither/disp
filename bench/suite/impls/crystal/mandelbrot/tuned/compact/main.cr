require "complex"

n = (ARGV[0]? || "200").to_i
step = 2.0 / n
puts "P4\n#{n} #{n}"
n.times do |y|
  row = Bytes.new((n + 7) // 8)
  n.times do |x|
    c = Complex.new(x * step - 1.5, y * step - 1)
    z = Complex.new(0, 0)
    row[x // 8] |= 128_u8 >> (x % 8) if 50.times.all? { (z = z * z + c).abs2 <= 4 }
  end
  STDOUT.write(row)
end
