defmodule Main do
  defp bodies do
    mass = 4.0 * :math.pi() * :math.pi()
    year = 365.24

    [sun | planets] = [
      {0.0, 0.0, 0.0,
          0.0, 0.0, 0.0, mass},
      {4.841431442464721, -1.1603200440274284, -0.10362204447112311,
          0.001660076642744037 * year, 0.007699011184197404 * year, -6.90460016972063e-05 * year, 0.0009547919384243266 * mass},
      {8.34336671824458, 4.124798564124305, -0.4035234171143214,
          -0.002767425107268624 * year, 0.004998528012349172 * year, 2.3041729757376393e-05 * year, 0.0002858859806661308 * mass},
      {12.894369562139131, -15.111151401698631, -0.22330757889265573,
          0.002964601375647616 * year, 0.0023784717395948095 * year, -2.9658956854023756e-05 * year, 4.366244043351563e-05 * mass},
      {15.379697114850917, -25.919314609987964, 0.17925877295037118,
          0.0026806777249038932 * year, 0.001628241700382423 * year, -9.515922545197159e-05 * year, 5.1513890204661145e-05 * mass}
    ]

    Enum.reduce(3..5, sun, fn k, s ->
      momentum = Enum.reduce(planets, 0.0, fn p, acc -> acc + elem(p, k) * elem(p, 6) end)
      put_elem(s, k, -momentum / mass)
    end)
    |> then(&[&1 | planets])
  end

  defp distance(a, b) do
    x = elem(a, 0) - elem(b, 0)
    y = elem(a, 1) - elem(b, 1)
    z = elem(a, 2) - elem(b, 2)
    {x, y, z, x * x + y * y + z * z}
  end

  defp energy([], total), do: total

  defp energy([{_, _, _, vx, vy, vz, m} = a | rest], total) do
    e = total + 0.5 * m * (vx * vx + vy * vy + vz * vz)

    next = Enum.reduce(rest, e, fn b, acc ->
      {_, _, _, d} = distance(a, b)
      acc - m * elem(b, 6) / :math.sqrt(d)
    end)

    energy(rest, next)
  end

  defp kick([], _dt), do: []

  defp kick([a | rest], dt) do
    {others, body} =
      Enum.map_reduce(rest, a, fn {x, y, z, u, v, w, m} = b, {ax, ay, az, au, av, aw, am} = current ->
        {dx, dy, dz, d} = distance(current, b)
        mag = dt / (d * :math.sqrt(d))
        {
          {x, y, z, u + dx * am * mag, v + dy * am * mag, w + dz * am * mag, m},
          {ax, ay, az, au - dx * m * mag, av - dy * m * mag, aw - dz * m * mag, am}
        }
      end)

    [body | kick(others, dt)]
  end

  defp advance(system, dt) do
    for {x, y, z, u, v, w, m} <- kick(system, dt) do
      {x + dt * u, y + dt * v, z + dt * w, u, v, w, m}
    end
  end

  def main(args) do
    n = Benchmark.number(args, 1000)

    Benchmark.run(fn ->
      start = bodies()
      final = Enum.reduce(1..n//1, start, fn _, system -> advance(system, 0.01) end)
      :io_lib.format("~.9f~n~.9f~n", [energy(start, 0.0), energy(final, 0.0)])
    end)
  end
end
