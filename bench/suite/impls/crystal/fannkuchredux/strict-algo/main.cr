n = ARGV[0]?.try(&.to_i) || 7
order = Array.new(n) { |i| i }
counts = Array.new(n) { |i| i + 1 }
perm = order.dup
checksum = best = 0
sign = 1
loop do
  perm.replace(order)
  flips = 0
  while (k = perm[0]) != 0
    ((k + 1) // 2).times { |i| perm.swap(i, k - i) }
    flips += 1
  end
  best = flips if flips > best
  checksum += sign * flips
  sign = -sign
  r = 1
  while r < n
    first = order[0]
    r.times { |i| order[i] = order[i + 1] }
    order[r] = first
    counts[r] -= 1
    break if counts[r] > 0
    counts[r] = r + 1
    r += 1
  end
  break if r == n
end
puts checksum
puts "Pfannkuchen(#{n}) = #{best}"
