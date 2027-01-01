defmodule Main do
  defp init do
    m = 4.0 * :math.pi() * :math.pi()
    y = 365.24

    ps = [
      {4.841431442464721, -1.1603200440274284, -0.10362204447112311, 0.001660076642744037 * y, 0.007699011184197404 * y, -6.90460016972063e-05 * y, 0.0009547919384243266 * m},
      {8.34336671824458, 4.124798564124305, -0.4035234171143214, -0.002767425107268624 * y, 0.004998528012349172 * y, 2.3041729757376393e-05 * y, 0.0002858859806661308 * m},
      {12.894369562139131, -15.111151401698631, -0.22330757889265573, 0.002964601375647616 * y, 0.0023784717395948095 * y, -2.9658956854023756e-05 * y, 4.366244043351563e-05 * m},
      {15.379697114850917, -25.919314609987964, 0.17925877295037118, 0.0026806777249038932 * y, 0.001628241700382423 * y, -9.515922545197159e-05 * y, 5.1513890204661145e-05 * m}
    ]

    {px, py, pz} = Enum.reduce(ps, {0.0, 0.0, 0.0}, fn {_, _, _, u, v, w, pm}, {a, b, c} -> {a + u * pm, b + v * pm, c + w * pm} end)
    [{0.0, 0.0, 0.0, -px / m, -py / m, -pz / m, m} | ps]
  end

  defp energy([], e), do: e
  defp energy([{x, y, z, u, v, w, m} | t], e) do
    e = e + 0.5 * m * (u * u + v * v + w * w)
    e = Enum.reduce(t, e, fn {bx, by, bz, _, _, _, bm}, a ->
      dx = x - bx; dy = y - by; dz = z - bz
      a - m * bm / :math.sqrt(dx * dx + dy * dy + dz * dz)
    end)
    energy(t, e)
  end

  defp kick([]), do: []
  defp kick([a | t]) do
    {rest, a} = Enum.map_reduce(t, a, fn {bx, by, bz, bu, bv, bw, bm}, {ax, ay, az, au, av, aw, am} ->
      dx = ax - bx; dy = ay - by; dz = az - bz
      d = dx * dx + dy * dy + dz * dz
      g = 0.01 / (d * :math.sqrt(d))
      {{bx, by, bz, bu + (dx * am) * g, bv + (dy * am) * g, bw + (dz * am) * g, bm},
       {ax, ay, az, au - (dx * bm) * g, av - (dy * bm) * g, aw - (dz * bm) * g, am}}
    end)
    [a | kick(rest)]
  end

  defp step(0, sys), do: sys
  defp step(n, sys), do: step(n - 1, for({x, y, z, u, v, w, m} <- kick(sys), do: {x + 0.01 * u, y + 0.01 * v, z + 0.01 * w, u, v, w, m}))

  def main(args) do
    n = case args do [a | _] -> String.to_integer(a); _ -> 1000 end
    s0 = init()
    IO.binwrite(:io_lib.format("~.9f~n~.9f~n", [energy(s0, 0.0), energy(step(n, s0), 0.0)]))
  end
end
