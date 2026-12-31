def apply(matrix, input, output)
  output.fill(0.0)
  src = input.to_unsafe
  dst = output.to_unsafe
  matrix.each do |row|
    values = row.to_unsafe
    sum = 0.0
    row.size.times { |j| sum += values[j] * src[j] }
    row.size.times { |j| dst[j] += values[j] * sum }
  end
end

n = (ARGV[0]? || "100").to_i
matrix = Array.new(n) do |i|
  Slice.new(n) do |j|
    s = i.to_i64 + j
    1.0 / (s * (s + 1) // 2 + i + 1)
  end
end
u = Slice.new(n, 1.0)
v = Slice.new(n, 0.0)
10.times do
  apply(matrix, u, v)
  apply(matrix, v, u)
end
uv = vv = 0.0
n.times do |i|
  uv += u[i] * v[i]
  vv += v[i] * v[i]
end
printf "%.9f\n", Math.sqrt(uv / vv)
