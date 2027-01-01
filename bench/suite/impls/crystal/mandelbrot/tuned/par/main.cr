def render(row, xs, ci)
  xs.each_with_index do |cr, x|
    zr, zi = cr, ci
    50.times do |i|
      tr, ti = zr * zr, zi * zi
      break if tr + ti > 4.0
      if i == 49
        row[x // 8] |= 128_u8 >> (x % 8)
        break
      end
      zi = (zr + zr) * zi + ci
      zr = tr - ti + cr
    end
  end
end

n = (ARGV[0]? || "200").to_i
scale = 2.0 / n
xs = Array.new(n) { |x| x * scale - 1.5 }
rows = Array.new(n) { Bytes.new((n + 7) // 8) }
# Reflection is exact only when rounding produced opposite coordinates.
workers = {(n + 255) // 256, 6}.min
stripe = ->(first : Int32) do
  first.step(to: n // 2, by: workers) do |y|
    ci = y * scale - 1.0
    render(rows[y], xs, ci)
    other = n - y
    next if other == n || other == y
    reflected = other * scale - 1.0
    if reflected == -ci
      rows[other].copy_from(rows[y])
    else
      render(rows[other], xs, reflected)
    end
  end
end

threads = Array.new(workers - 1) do |i|
  Thread.new { stripe.call(i + 1) }
end
stripe.call(0)
threads.each(&.join)
puts "P4\n#{n} #{n}"
rows.each { |row| STDOUT.write(row) }
