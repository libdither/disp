SOLAR_MASS    = 4.0 * Math::PI * Math::PI
DAYS_PER_YEAR = 365.24
bodies = [
  [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, SOLAR_MASS],
  [
    4.84143144246472090e00,
    -1.16032004402742839e00,
    -1.03622044471123109e-01,
    1.66007664274403694e-03 * DAYS_PER_YEAR,
    7.69901118419740425e-03 * DAYS_PER_YEAR,
    -6.90460016972063023e-05 * DAYS_PER_YEAR,
    9.54791938424326609e-04 * SOLAR_MASS,
  ],
  [
    8.34336671824457987e00,
    4.12479856412430479e00,
    -4.03523417114321381e-01,
    -2.76742510726862411e-03 * DAYS_PER_YEAR,
    4.99852801234917238e-03 * DAYS_PER_YEAR,
    2.30417297573763929e-05 * DAYS_PER_YEAR,
    2.85885980666130812e-04 * SOLAR_MASS,
  ],
  [
    1.28943695621391310e01,
    -1.51111514016986312e01,
    -2.23307578892655734e-01,
    2.96460137564761618e-03 * DAYS_PER_YEAR,
    2.37847173959480950e-03 * DAYS_PER_YEAR,
    -2.96589568540237556e-05 * DAYS_PER_YEAR,
    4.36624404335156298e-05 * SOLAR_MASS,
  ],
  [
    1.53796971148509165e01,
    -2.59193146099879641e01,
    1.79258772950371181e-01,
    2.68067772490389322e-03 * DAYS_PER_YEAR,
    1.62824170038242295e-03 * DAYS_PER_YEAR,
    -9.51592254519715870e-05 * DAYS_PER_YEAR,
    5.15138902046611451e-05 * SOLAR_MASS,
  ],
]

def distance_squared(a, b)
  dx = a[0] - b[0]
  dy = a[1] - b[1]
  dz = a[2] - b[2]
  dx * dx + dy * dy + dz * dz
end

def energy(bodies)
  total = 0.0
  bodies.each_with_index do |a, i|
    total += 0.5 * a[6] * (a[3] * a[3] + a[4] * a[4] + a[5] * a[5])
    (i + 1...bodies.size).each do |j|
      b = bodies[j]
      total -= a[6] * b[6] / Math.sqrt(distance_squared(a, b))
    end
  end
  total
end

def advance(bodies, dt)
  bodies.each_with_index do |a, i|
    (i + 1...bodies.size).each do |j|
      b = bodies[j]
      d2 = distance_squared(a, b)
      mag = dt / (d2 * Math.sqrt(d2))
      3.times do |k|
        delta = a[k] - b[k]
        a[k + 3] -= delta * b[6] * mag
        b[k + 3] += delta * a[6] * mag
      end
    end
  end
  bodies.each do |body|
    3.times { |k| body[k] += dt * body[k + 3] }
  end
end

3.times do |k|
  momentum = 0.0
  bodies.each { |body| momentum += body[k + 3] * body[6] }
  bodies[0][k + 3] = -momentum / SOLAR_MASS
end
printf "%.9f\n", energy(bodies)
(ARGV[0]?.try(&.to_i) || 1000).times { advance(bodies, 0.01) }
printf "%.9f\n", energy(bodies)
