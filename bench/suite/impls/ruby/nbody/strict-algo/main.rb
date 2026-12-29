# frozen_string_literal: true

PI = 3.141592653589793
SOLAR_MASS = 4.0 * PI * PI
DAYS_PER_YEAR = 365.24

def initial_bodies
  bodies = [
    [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, SOLAR_MASS],
    [
      4.84143144246472090e+00,
      -1.16032004402742839e+00,
      -1.03622044471123109e-01,
      1.66007664274403694e-03 * DAYS_PER_YEAR,
      7.69901118419740425e-03 * DAYS_PER_YEAR,
      -6.90460016972063023e-05 * DAYS_PER_YEAR,
      9.54791938424326609e-04 * SOLAR_MASS,
    ],
    [
      8.34336671824457987e+00,
      4.12479856412430479e+00,
      -4.03523417114321381e-01,
      -2.76742510726862411e-03 * DAYS_PER_YEAR,
      4.99852801234917238e-03 * DAYS_PER_YEAR,
      2.30417297573763929e-05 * DAYS_PER_YEAR,
      2.85885980666130812e-04 * SOLAR_MASS,
    ],
    [
      1.28943695621391310e+01,
      -1.51111514016986312e+01,
      -2.23307578892655734e-01,
      2.96460137564761618e-03 * DAYS_PER_YEAR,
      2.37847173959480950e-03 * DAYS_PER_YEAR,
      -2.96589568540237556e-05 * DAYS_PER_YEAR,
      4.36624404335156298e-05 * SOLAR_MASS,
    ],
    [
      1.53796971148509165e+01,
      -2.59193146099879641e+01,
      1.79258772950371181e-01,
      2.68067772490389322e-03 * DAYS_PER_YEAR,
      1.62824170038242295e-03 * DAYS_PER_YEAR,
      -9.51592254519715870e-05 * DAYS_PER_YEAR,
      5.15138902046611451e-05 * SOLAR_MASS,
    ],
  ]

  px = 0.0
  py = 0.0
  pz = 0.0
  bodies.each do |b|
    px += b[3] * b[6]
    py += b[4] * b[6]
    pz += b[5] * b[6]
  end
  bodies[0][3] = -px / SOLAR_MASS
  bodies[0][4] = -py / SOLAR_MASS
  bodies[0][5] = -pz / SOLAR_MASS
  bodies
end

def energy(bodies)
  e = 0.0
  n = bodies.length
  i = 0
  while i < n
    bi = bodies[i]
    e += 0.5 * bi[6] * (bi[3] * bi[3] + bi[4] * bi[4] + bi[5] * bi[5])
    j = i + 1
    while j < n
      bj = bodies[j]
      dx = bi[0] - bj[0]
      dy = bi[1] - bj[1]
      dz = bi[2] - bj[2]
      dist = Math.sqrt(dx * dx + dy * dy + dz * dz)
      e -= (bi[6] * bj[6]) / dist
      j += 1
    end
    i += 1
  end
  e
end

def advance(bodies, steps, dt)
  n = bodies.length
  k = 0
  while k < steps
    i = 0
    while i < n
      bi = bodies[i]
      j = i + 1
      while j < n
        bj = bodies[j]
        dx = bi[0] - bj[0]
        dy = bi[1] - bj[1]
        dz = bi[2] - bj[2]
        d2 = dx * dx + dy * dy + dz * dz
        mag = dt / (d2 * Math.sqrt(d2))
        bi[3] -= dx * bj[6] * mag
        bi[4] -= dy * bj[6] * mag
        bi[5] -= dz * bj[6] * mag
        bj[3] += dx * bi[6] * mag
        bj[4] += dy * bi[6] * mag
        bj[5] += dz * bi[6] * mag
        j += 1
      end
      i += 1
    end
    i = 0
    while i < n
      b = bodies[i]
      b[0] += dt * b[3]
      b[1] += dt * b[4]
      b[2] += dt * b[5]
      i += 1
    end
    k += 1
  end
end

def solve(steps)
  bodies = initial_bodies
  e0 = energy(bodies)
  advance(bodies, steps, 0.01)
  e1 = energy(bodies)
  format("%.9f\n%.9f\n", e0, e1)
end

steps = (ARGV[0] && !ARGV[0].strip.empty?) ? ARGV[0].to_i : 1000
raw_iters = ENV["BENCH_ITERS"]
iters = raw_iters && !raw_iters.empty? ? (Integer(raw_iters, 10) rescue 0) : 0
if iters > 0
  out = nil
  iters.times do
    t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond)
    out = solve(steps)
    dt = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond) - t0
    $stderr.write("ITER_NS #{dt}\n")
  end
  $stdout.write(out)
else
  $stdout.write(solve(steps))
end
