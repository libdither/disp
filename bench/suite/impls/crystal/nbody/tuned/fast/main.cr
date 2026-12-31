sun = 4 * Math::PI * Math::PI
year = 365.24
bodies = [
  StaticArray[0.0, 0.0, 0.0, 0.0, 0.0, 0.0, sun],
  StaticArray[4.841431442464721, -1.1603200440274284, -0.10362204447112311,
    0.001660076642744037 * year, 0.007699011184197404 * year, -0.0000690460016972063 * year,
    0.0009547919384243266 * sun],
  StaticArray[8.34336671824458, 4.124798564124305, -0.4035234171143214,
    -0.002767425107268624 * year, 0.004998528012349172 * year, 0.000023041729757376393 * year,
    0.0002858859806661308 * sun],
  StaticArray[12.894369562139131, -15.111151401698631, -0.22330757889265573,
    0.002964601375647616 * year, 0.0023784717395948095 * year, -0.000029658956854023756 * year,
    0.00004366244043351563 * sun],
  StaticArray[15.379697114850917, -25.919314609987964, 0.17925877295037118,
    0.0026806777249038932 * year, 0.001628241700382423 * year, -0.00009515922545197159 * year,
    0.000051513890204661145 * sun]
]
star = bodies[0]
3.times { |k| star[k + 3] = -bodies.sum { |b| b[k + 3] * b[6] } / sun }
bodies[0] = star

def energy(bodies)
  total = 0.0
  bodies.each_with_index do |a, i|
    total += 0.5 * a[6] * (a[3] * a[3] + a[4] * a[4] + a[5] * a[5])
    (i + 1...5).each do |j|
      b = bodies[j]
      dx, dy, dz = a[0] - b[0], a[1] - b[1], a[2] - b[2]
      total -= a[6] * b[6] / Math.sqrt(dx * dx + dy * dy + dz * dz)
    end
  end
  printf "%.9f\n", total
end

def advance(data)
  {% for i in 0...5 %}
    a = data[{{i}}]
    {% for j in (i + 1)...5 %}
      b = data[{{j}}]
      dx, dy, dz = a[0] - b[0], a[1] - b[1], a[2] - b[2]
      d2 = dx * dx + dy * dy + dz * dz
      mag = 0.01 / (d2 * Math.sqrt(d2))
      {% for k in 0...3 %}
        delta = a[{{k}}] - b[{{k}}]
        a[{{k + 3}}] -= delta * b[6] * mag
        b[{{k + 3}}] += delta * a[6] * mag
      {% end %}
      data[{{j}}] = b
    {% end %}
    3.times { |k| a[k] += 0.01 * a[k + 3] }
    data[{{i}}] = a
  {% end %}
end

energy(bodies)
data = bodies.to_unsafe
(ARGV[0]? || "1000").to_i.times { advance(data) }
energy(bodies)
