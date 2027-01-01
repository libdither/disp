def mul(u, transpose = false)
  Array.new(u.size) do |i|
    u.size.times.sum do |j|
      s = i.to_i64 + j
      (1.0 / (s * (s + 1) // 2 + (transpose ? j : i) + 1)) * u[j]
    end
  end
end

u = v = Array.new((ARGV[0]? || "100").to_i, 1.0)
20.times { v, u = u, mul(mul(u), true) }
uv = vv = 0.0
v.each_with_index do |x, i|
  uv += u[i] * x
  vv += x * x
end
printf "%.9f\n", Math.sqrt(uv / vv)
