def multiply(input, output, transpose)
  input.size.times do |i|
    sum = 0.0
    input.each_with_index do |value, j|
      s = i.to_i64 + j.to_i64
      denominator = s * (s + 1) // 2 + (transpose ? j : i) + 1
      sum += (1.0 / denominator) * value
    end
    output[i] = sum
  end
end

n = ARGV[0]?.try(&.to_i) || 100
u = Array.new(n, 1.0)
v = Array.new(n, 0.0)
tmp = Array.new(n, 0.0)
10.times do
  multiply(u, tmp, false)
  multiply(tmp, v, true)
  multiply(v, tmp, false)
  multiply(tmp, u, true)
end
uv = vv = 0.0
n.times do |i|
  uv += u[i] * v[i]
  vv += v[i] * v[i]
end
printf "%.9f\n", Math.sqrt(uv / vv)
