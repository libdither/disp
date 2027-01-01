sun = 4 * Math::PI * Math::PI
year = 365.24
bodies = [
  [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, sun],
  [4.841431442464721, -1.1603200440274284, -0.10362204447112311,
    0.001660076642744037 * year, 0.007699011184197404 * year, -0.0000690460016972063 * year,
    0.0009547919384243266 * sun],
  [8.34336671824458, 4.124798564124305, -0.4035234171143214,
    -0.002767425107268624 * year, 0.004998528012349172 * year, 0.000023041729757376393 * year,
    0.0002858859806661308 * sun],
  [12.894369562139131, -15.111151401698631, -0.22330757889265573,
    0.002964601375647616 * year, 0.0023784717395948095 * year, -0.000029658956854023756 * year,
    0.00004366244043351563 * sun],
  [15.379697114850917, -25.919314609987964, 0.17925877295037118,
    0.0026806777249038932 * year, 0.001628241700382423 * year, -0.00009515922545197159 * year,
    0.000051513890204661145 * sun]
]
3.times { |k| bodies[0][k + 3] = -bodies.sum { |b| b[k + 3] * b[6] } / sun }

def step(bodies, report)
  energy = 0.0
  bodies.each_with_index do |a, i|
    energy += 0.5 * a[6] * 3.times.sum { |k| a[k + 3] ** 2 } if report
    (i + 1...5).each do |j|
      b = bodies[j]
      d = 3.times.sum { |k| (a[k] - b[k]) ** 2 }
      if report
        energy -= a[6] * b[6] / Math.sqrt(d)
      else
        mag = 0.01 / (d * Math.sqrt(d))
        3.times do |k|
          dx = a[k] - b[k]
          a[k + 3] -= dx * b[6] * mag
          b[k + 3] += dx * a[6] * mag
        end
      end
    end
  end
  return printf "%.9f\n", energy if report
  bodies.each { |b| 3.times { |k| b[k] += 0.01 * b[k + 3] } }
end

step(bodies, true)
(ARGV[0]? || "1000").to_i.times { step(bodies, false) }
step(bodies, true)
