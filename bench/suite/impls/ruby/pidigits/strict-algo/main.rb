# frozen_string_literal: true

def solve(n)
  acc = 0
  den = 1
  num = 1
  k = 0
  i = 0
  out = []
  line = String.new(capacity: 12)

  while i < n
    k += 1
    k2 = (k << 1) + 1
    acc += num << 1
    acc *= k2
    den *= k2
    num *= k
    next if num > acc

    tmp = num * 3 + acc
    d3 = tmp / den
    d4 = (tmp + num) / den
    next if d3 != d4

    line << (48 + d3)
    i += 1
    if line.bytesize == 10
      out << "#{line}\t:#{i}\n"
      line.clear
    end
    acc -= den * d3
    acc *= 10
    num *= 10
  end

  out << "#{line.ljust(10)}\t:#{i}\n" unless line.empty?
  out.join
end

n = (ARGV[0] && !ARGV[0].strip.empty?) ? ARGV[0].to_i : 30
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
