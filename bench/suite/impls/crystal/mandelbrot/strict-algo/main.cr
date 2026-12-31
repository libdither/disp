n = ARGV[0]?.try(&.to_i) || 200
inv_n = 2.0 / n
puts "P4\n#{n} #{n}"
row = Bytes.new((n + 7) // 8)
n.times do |y|
  row.fill(0_u8)
  ci = y * inv_n - 1.0
  n.times do |x|
    cr = x * inv_n - 1.5
    zr, zi = cr, ci
    inside = true
    50.times do
      tr, ti = zr * zr, zi * zi
      if tr + ti > 4.0
        inside = false
        break
      end
      zi = (zr + zr) * zi + ci
      zr = tr - ti + cr
    end
    row[x // 8] |= 128_u8 >> (x % 8) if inside
  end
  STDOUT.write(row)
end
