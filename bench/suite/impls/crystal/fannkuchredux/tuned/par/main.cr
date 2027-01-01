def block_result(n, rotation)
  order = Slice.new(n) { |i| i }.rotate!(rotation)
  count = Slice.new(n, 0)
  perm = order.dup
  sum = 0_i64
  sign = 1
  best = 0
  limit = n < 3 ? n : n - 1
  loop do
    k = order[0]
    if k > 0
      perm.copy_from(order)
      flips = 0
      while k > 0
        next_k = perm[k]
        perm[k] = k
        i = 1
        while 2 * i < k
          perm.swap(i, k - i)
          i += 1
        end
        k = next_k
        flips += 1
      end
      sum += sign * flips
      best = flips if flips > best
    end
    sign = -sign
    r = 1
    while r < limit
      order[0..r].rotate!
      count[r] += 1
      break if count[r] <= r
      count[r] = 0
      r += 1
    end
    break if r >= limit
  end
  {sum, best}
end

n = (ARGV[0]? || "7").to_i
# For n >= 3 each rotation spans an even number of permutations.
results = Array.new(n < 3 ? 1 : n, {0_i64, 0})
workers = results.map_with_index do |_, rotation|
  Thread.new { results[rotation] = block_result(n, rotation) if n > 0 }
end
workers.each(&.join)
puts results.sum(&.[0])
puts "Pfannkuchen(#{n}) = #{results.max_of(&.[1])}"
