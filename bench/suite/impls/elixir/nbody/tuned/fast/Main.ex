defmodule Main do
  @pi 3.141592653589793
  @sm 4.0 * @pi * @pi
  @dy 365.24

  @m0 @sm
  @m1 9.54791938424326609e-04 * @sm
  @m2 2.85885980666130812e-04 * @sm
  @m3 4.36624404335156298e-05 * @sm
  @m4 5.15138902046611451e-05 * @sm

  defp step(
         0,
         x0, y0, z0, vx0, vy0, vz0,
         x1, y1, z1, vx1, vy1, vz1,
         x2, y2, z2, vx2, vy2, vz2,
         x3, y3, z3, vx3, vy3, vz3,
         x4, y4, z4, vx4, vy4, vz4
       ) do
    {x0, y0, z0, vx0, vy0, vz0, x1, y1, z1, vx1, vy1, vz1, x2, y2, z2, vx2, vy2, vz2, x3, y3, z3, vx3, vy3, vz3, x4, y4, z4, vx4, vy4, vz4}
  end

  defp step(
         n,
         x0, y0, z0, vx0, vy0, vz0,
         x1, y1, z1, vx1, vy1, vz1,
         x2, y2, z2, vx2, vy2, vz2,
         x3, y3, z3, vx3, vy3, vz3,
         x4, y4, z4, vx4, vy4, vz4
       ) do
    # Pair (0, 1)
    dx = x0 - x1; dy = y0 - y1; dz = z0 - z1
    d2 = dx * dx + dy * dy + dz * dz
    g = 0.01 / (d2 * :math.sqrt(d2))
    vx0 = vx0 - (dx * @m1) * g; vy0 = vy0 - (dy * @m1) * g; vz0 = vz0 - (dz * @m1) * g
    vx1 = vx1 + (dx * @m0) * g; vy1 = vy1 + (dy * @m0) * g; vz1 = vz1 + (dz * @m0) * g

    # Pair (0, 2)
    dx = x0 - x2; dy = y0 - y2; dz = z0 - z2
    d2 = dx * dx + dy * dy + dz * dz
    g = 0.01 / (d2 * :math.sqrt(d2))
    vx0 = vx0 - (dx * @m2) * g; vy0 = vy0 - (dy * @m2) * g; vz0 = vz0 - (dz * @m2) * g
    vx2 = vx2 + (dx * @m0) * g; vy2 = vy2 + (dy * @m0) * g; vz2 = vz2 + (dz * @m0) * g

    # Pair (0, 3)
    dx = x0 - x3; dy = y0 - y3; dz = z0 - z3
    d2 = dx * dx + dy * dy + dz * dz
    g = 0.01 / (d2 * :math.sqrt(d2))
    vx0 = vx0 - (dx * @m3) * g; vy0 = vy0 - (dy * @m3) * g; vz0 = vz0 - (dz * @m3) * g
    vx3 = vx3 + (dx * @m0) * g; vy3 = vy3 + (dy * @m0) * g; vz3 = vz3 + (dz * @m0) * g

    # Pair (0, 4)
    dx = x0 - x4; dy = y0 - y4; dz = z0 - z4
    d2 = dx * dx + dy * dy + dz * dz
    g = 0.01 / (d2 * :math.sqrt(d2))
    vx0 = vx0 - (dx * @m4) * g; vy0 = vy0 - (dy * @m4) * g; vz0 = vz0 - (dz * @m4) * g
    vx4 = vx4 + (dx * @m0) * g; vy4 = vy4 + (dy * @m0) * g; vz4 = vz4 + (dz * @m0) * g

    # Pair (1, 2)
    dx = x1 - x2; dy = y1 - y2; dz = z1 - z2
    d2 = dx * dx + dy * dy + dz * dz
    g = 0.01 / (d2 * :math.sqrt(d2))
    vx1 = vx1 - (dx * @m2) * g; vy1 = vy1 - (dy * @m2) * g; vz1 = vz1 - (dz * @m2) * g
    vx2 = vx2 + (dx * @m1) * g; vy2 = vy2 + (dy * @m1) * g; vz2 = vz2 + (dz * @m1) * g

    # Pair (1, 3)
    dx = x1 - x3; dy = y1 - y3; dz = z1 - z3
    d2 = dx * dx + dy * dy + dz * dz
    g = 0.01 / (d2 * :math.sqrt(d2))
    vx1 = vx1 - (dx * @m3) * g; vy1 = vy1 - (dy * @m3) * g; vz1 = vz1 - (dz * @m3) * g
    vx3 = vx3 + (dx * @m1) * g; vy3 = vy3 + (dy * @m1) * g; vz3 = vz3 + (dz * @m1) * g

    # Pair (1, 4)
    dx = x1 - x4; dy = y1 - y4; dz = z1 - z4
    d2 = dx * dx + dy * dy + dz * dz
    g = 0.01 / (d2 * :math.sqrt(d2))
    vx1 = vx1 - (dx * @m4) * g; vy1 = vy1 - (dy * @m4) * g; vz1 = vz1 - (dz * @m4) * g
    vx4 = vx4 + (dx * @m1) * g; vy4 = vy4 + (dy * @m1) * g; vz4 = vz4 + (dz * @m1) * g

    # Pair (2, 3)
    dx = x2 - x3; dy = y2 - y3; dz = z2 - z3
    d2 = dx * dx + dy * dy + dz * dz
    g = 0.01 / (d2 * :math.sqrt(d2))
    vx2 = vx2 - (dx * @m3) * g; vy2 = vy2 - (dy * @m3) * g; vz2 = vz2 - (dz * @m3) * g
    vx3 = vx3 + (dx * @m2) * g; vy3 = vy3 + (dy * @m2) * g; vz3 = vz3 + (dz * @m2) * g

    # Pair (2, 4)
    dx = x2 - x4; dy = y2 - y4; dz = z2 - z4
    d2 = dx * dx + dy * dy + dz * dz
    g = 0.01 / (d2 * :math.sqrt(d2))
    vx2 = vx2 - (dx * @m4) * g; vy2 = vy2 - (dy * @m4) * g; vz2 = vz2 - (dz * @m4) * g
    vx4 = vx4 + (dx * @m2) * g; vy4 = vy4 + (dy * @m2) * g; vz4 = vz4 + (dz * @m2) * g

    # Pair (3, 4)
    dx = x3 - x4; dy = y3 - y4; dz = z3 - z4
    d2 = dx * dx + dy * dy + dz * dz
    g = 0.01 / (d2 * :math.sqrt(d2))
    vx3 = vx3 - (dx * @m4) * g; vy3 = vy3 - (dy * @m4) * g; vz3 = vz3 - (dz * @m4) * g
    vx4 = vx4 + (dx * @m3) * g; vy4 = vy4 + (dy * @m3) * g; vz4 = vz4 + (dz * @m3) * g

    step(
      n - 1,
      x0 + 0.01 * vx0, y0 + 0.01 * vy0, z0 + 0.01 * vz0, vx0, vy0, vz0,
      x1 + 0.01 * vx1, y1 + 0.01 * vy1, z1 + 0.01 * vz1, vx1, vy1, vz1,
      x2 + 0.01 * vx2, y2 + 0.01 * vy2, z2 + 0.01 * vz2, vx2, vy2, vz2,
      x3 + 0.01 * vx3, y3 + 0.01 * vy3, z3 + 0.01 * vz3, vx3, vy3, vz3,
      x4 + 0.01 * vx4, y4 + 0.01 * vy4, z4 + 0.01 * vz4, vx4, vy4, vz4
    )
  end

  defp pot(ax, ay, az, am, bx, by, bz, bm) do
    dx = ax - bx; dy = ay - by; dz = az - bz
    am * bm / :math.sqrt(dx * dx + dy * dy + dz * dz)
  end

  defp energy({x0, y0, z0, vx0, vy0, vz0, x1, y1, z1, vx1, vy1, vz1, x2, y2, z2, vx2, vy2, vz2, x3, y3, z3, vx3, vy3, vz3, x4, y4, z4, vx4, vy4, vz4}) do
    0.5 * @m0 * (vx0 * vx0 + vy0 * vy0 + vz0 * vz0) -
      pot(x0, y0, z0, @m0, x1, y1, z1, @m1) -
      pot(x0, y0, z0, @m0, x2, y2, z2, @m2) -
      pot(x0, y0, z0, @m0, x3, y3, z3, @m3) -
      pot(x0, y0, z0, @m0, x4, y4, z4, @m4) +
      0.5 * @m1 * (vx1 * vx1 + vy1 * vy1 + vz1 * vz1) -
      pot(x1, y1, z1, @m1, x2, y2, z2, @m2) -
      pot(x1, y1, z1, @m1, x3, y3, z3, @m3) -
      pot(x1, y1, z1, @m1, x4, y4, z4, @m4) +
      0.5 * @m2 * (vx2 * vx2 + vy2 * vy2 + vz2 * vz2) -
      pot(x2, y2, z2, @m2, x3, y3, z3, @m3) -
      pot(x2, y2, z2, @m2, x4, y4, z4, @m4) +
      0.5 * @m3 * (vx3 * vx3 + vy3 * vy3 + vz3 * vz3) -
      pot(x3, y3, z3, @m3, x4, y4, z4, @m4) +
      0.5 * @m4 * (vx4 * vx4 + vy4 * vy4 + vz4 * vz4)
  end

  def main(args) do
    n = case args do [a | _] -> String.to_integer(a); _ -> 1000 end
    x1 = 4.84143144246472090e00; y1 = -1.16032004402742839e00; z1 = -1.03622044471123109e-01
    vx1 = 1.66007664274403694e-03 * @dy; vy1 = 7.69901118419740425e-03 * @dy; vz1 = -6.90460016972063023e-05 * @dy
    x2 = 8.34336671824457987e00; y2 = 4.12479856412430479e00; z2 = -4.03523417114321381e-01
    vx2 = -2.76742510726862411e-03 * @dy; vy2 = 4.99852801234917238e-03 * @dy; vz2 = 2.30417297573763929e-05 * @dy
    x3 = 1.28943695621391310e01; y3 = -1.51111514016986312e01; z3 = -2.23307578892655734e-01
    vx3 = 2.96460137564761618e-03 * @dy; vy3 = 2.37847173959480950e-03 * @dy; vz3 = -2.96589568540237556e-05 * @dy
    x4 = 1.53796971148509165e01; y4 = -2.59193146099879641e01; z4 = 1.79258772950371181e-01
    vx4 = 2.68067772490389322e-03 * @dy; vy4 = 1.62824170038242295e-03 * @dy; vz4 = -9.51592254519715870e-05 * @dy
    vx0 = -(vx1 * @m1 + vx2 * @m2 + vx3 * @m3 + vx4 * @m4) / @sm
    vy0 = -(vy1 * @m1 + vy2 * @m2 + vy3 * @m3 + vy4 * @m4) / @sm
    vz0 = -(vz1 * @m1 + vz2 * @m2 + vz3 * @m3 + vz4 * @m4) / @sm

    s0 = {0.0, 0.0, 0.0, vx0, vy0, vz0, x1, y1, z1, vx1, vy1, vz1, x2, y2, z2, vx2, vy2, vz2, x3, y3, z3, vx3, vy3, vz3, x4, y4, z4, vx4, vy4, vz4}
    s1 = step(n, 0.0, 0.0, 0.0, vx0, vy0, vz0, x1, y1, z1, vx1, vy1, vz1, x2, y2, z2, vx2, vy2, vz2, x3, y3, z3, vx3, vy3, vz3, x4, y4, z4, vx4, vy4, vz4)
    IO.binwrite(:io_lib.format("~.9f~n~.9f~n", [energy(s0), energy(s1)]))
  end
end
