defmodule Main do
  defp dot_loop([u0, u1, u2, u3 | rest], d0, s0, acc) when is_float(acc) do
    d1 = d0 + s0
    d2 = d1 + s0 + 1
    d3 = d2 + s0 + 2
    acc = acc + 1.0 / d0 * u0 + 1.0 / d1 * u1 + 1.0 / d2 * u2 + 1.0 / d3 * u3
    dot_loop(rest, d3 + s0 + 3, s0 + 4, acc)
  end

  defp dot_loop([u0 | rest], d, s, acc) when is_float(acc) do
    dot_loop(rest, d + s, s + 1, acc + 1.0 / d * u0)
  end

  defp dot_loop([], _d, _s, acc), do: acc

  defp mul_av(i, n, _u, acc) when i == n, do: :lists.reverse(acc)

  defp mul_av(i, n, u, acc) do
    d0 = div(i * (i + 1), 2) + i + 1
    mul_av(i + 1, n, u, [dot_loop(u, d0, i + 1, 0.0) | acc])
  end

  defp mul_atv(i, n, _u, acc) when i == n, do: :lists.reverse(acc)

  defp mul_atv(i, n, u, acc) do
    d0 = div(i * (i + 1), 2) + 1
    mul_atv(i + 1, n, u, [dot_loop(u, d0, i + 2, 0.0) | acc])
  end

  defp power(0, _n, u, v), do: {u, v}

  defp power(k, n, u, _v) do
    v = mul_atv(0, n, mul_av(0, n, u, []), [])
    u2 = mul_atv(0, n, mul_av(0, n, v, []), [])
    power(k - 1, n, u2, v)
  end

  defp final_dots([], [], vbv, vv), do: {vbv, vv}
  defp final_dots([ui | us], [vi | vs], vbv, vv), do: final_dots(us, vs, vbv + ui * vi, vv + vi * vi)

  def main(args) do
    n = case args do [a | _] -> String.to_integer(a); _ -> 100 end
    u0 = List.duplicate(1.0, n)
    {u, v} = power(10, n, u0, u0)
    {vbv, vv} = final_dots(u, v, 0.0, 0.0)
    IO.binwrite(:io_lib.format("~.9f~n", [:math.sqrt(vbv / vv)]))
  end
end
