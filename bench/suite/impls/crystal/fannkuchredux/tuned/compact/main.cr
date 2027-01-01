n = (ARGV[0]? || "7").to_i
order = Slice.new(n) { |i| i }
count = Slice.new(n, 0)
best = sum = 0
sign = 1
loop do
  perm = order.dup
  flips = 0
  while (k = perm.first? || 0) > 0
    perm[0..k].reverse!
    flips += 1
  end
  best = {best, flips}.max
  sum += sign * flips
  sign = -sign
  break unless (1...n).any? do |i|
    order[0..i].rotate!
    (count[i] = (count[i] + 1) % (i + 1)) > 0
  end
end
puts sum
puts "Pfannkuchen(#{n}) = #{best}"
