# frozen_string_literal: true

def mul_av(u, out, n)
  i = 0
  while i < n
    s = 0.0
    i1 = i + 1
    ij = i
    j = 0
    while j < n
      s += (1.0 / (((ij * (ij + 1)) >> 1) + i1)) * u[j]
      ij += 1
      j += 1
    end
    out[i] = s
    i += 1
  end
end

def mul_atv(u, out, n)
  i = 0
  while i < n
    s = 0.0
    ij = i
    j = 0
    while j < n
      s += (1.0 / (((ij * (ij + 1)) >> 1) + j + 1)) * u[j]
      ij += 1
      j += 1
    end
    out[i] = s
    i += 1
  end
end

def solve(n)
  u = Array.new(n, 1.0)
  v = Array.new(n, 0.0)
  tmp = Array.new(n, 0.0)

  10.times do
    mul_av(u, tmp, n)
    mul_atv(tmp, v, n)
    mul_av(v, tmp, n)
    mul_atv(tmp, u, n)
  end

  v_bv = 0.0
  vv = 0.0
  i = 0
  while i < n
    vi = v[i]
    v_bv += u[i] * vi
    vv += vi * vi
    i += 1
  end
  format("%.9f\n", Math.sqrt(v_bv / vv))
end

n = (ARGV[0] && !ARGV[0].strip.empty?) ? ARGV[0].to_i : 100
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
