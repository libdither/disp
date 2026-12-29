# frozen_string_literal: true

def solve(n)
  return "0\nPfannkuchen(#{n}) = 0\n" if n <= 1

  perm = Array.new(n, 0)
  perm1 = Array.new(n) { |i| i }
  count = Array.new(n) { |i| i + 1 }

  max_flips = 0
  checksum = 0
  perm_idx = 0

  loop do
    k = perm1[0]
    if k != 0
      i = 0
      while i < n
        perm[i] = perm1[i]
        i += 1
      end
      flips = 0
      while k != 0
        lo = 0
        hi = k
        while lo < hi
          tmp = perm[lo]
          perm[lo] = perm[hi]
          perm[hi] = tmp
          lo += 1
          hi -= 1
        end
        flips += 1
        k = perm[0]
      end
      max_flips = flips if flips > max_flips
      if (perm_idx & 1) == 0
        checksum += flips
      else
        checksum -= flips
      end
    end
    perm_idx += 1

    # Advance permutation in exact CLBG order
    tmp = perm1[0]
    perm1[0] = perm1[1]
    perm1[1] = tmp
    c = count[1] - 1
    if c > 0
      count[1] = c
      next
    end
    count[1] = 2

    r = 2
    loop do
      return "#{checksum}\nPfannkuchen(#{n}) = #{max_flips}\n" if r == n

      p0 = perm1[0]
      i = 0
      while i < r
        perm1[i] = perm1[i + 1]
        i += 1
      end
      perm1[r] = p0
      c = count[r] - 1
      if c > 0
        count[r] = c
        break
      end
      count[r] = r + 1
      r += 1
    end
  end
end

n = (ARGV[0] && !ARGV[0].strip.empty?) ? ARGV[0].to_i : 7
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
