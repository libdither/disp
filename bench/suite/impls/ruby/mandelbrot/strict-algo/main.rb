# frozen_string_literal: true

def solve(n)
  header = "P4\n#{n} #{n}\n".b
  row_bytes = (n + 7) >> 3
  out = String.new(capacity: header.bytesize + n * row_bytes, encoding: Encoding::BINARY)
  out << header

  inv_n = 2.0 / n.to_f
  crs = Array.new(n) { |x| x.to_f * inv_n - 1.5 }

  y = 0
  while y < n
    ci = y.to_f * inv_n - 1.0
    bit_acc = 0
    bit_num = 0
    x = 0
    while x < n
      cr = crs[x]
      zr = cr
      zi = ci
      bit = 1
      iter = 0
      while iter < 50
        tr = zr * zr
        ti = zi * zi
        if tr + ti > 4.0
          bit = 0
          break
        end
        zi = (zr + zr) * zi + ci
        zr = tr - ti + cr
        iter += 1
      end
      bit_acc = (bit_acc << 1) | bit
      bit_num += 1
      if bit_num == 8
        out << bit_acc
        bit_acc = 0
        bit_num = 0
      end
      x += 1
    end
    out << (bit_acc << (8 - bit_num)) if bit_num > 0
    y += 1
  end

  out
end

n = (ARGV[0] && !ARGV[0].strip.empty?) ? ARGV[0].to_i : 200
$stdout.binmode
raw_iters = ENV["BENCH_ITERS"]
iters = raw_iters && !raw_iters.empty? ? (Integer(raw_iters, 10) rescue 0) : 0
if iters > 0
  out = nil
  iters.times do
    t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond)
    out = solve(n)
    dt = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond) - t0
    $stderr.write("ITER_NS #{dt}\n")
  end
  $stdout.write(out)
else
  $stdout.write(solve(n))
end
