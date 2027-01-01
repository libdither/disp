defmodule Main do
  defp flips([0 | _], n), do: n
  defp flips([1, a | t], n), do: flips([a, 1 | t], n + 1)
  defp flips([2, a, b | t], n), do: flips([b, a, 2 | t], n + 1)
  defp flips([3, a, b, c | t], n), do: flips([c, b, a, 3 | t], n + 1)
  defp flips([4, a, b, c, d | t], n), do: flips([d, c, b, a, 4 | t], n + 1)
  defp flips([5, a, b, c, d, e | t], n), do: flips([e, d, c, b, a, 5 | t], n + 1)
  defp flips([6, a, b, c, d, e, f | t], n), do: flips([f, e, d, c, b, a, 6 | t], n + 1)
  defp flips([7, a, b, c, d, e, f, g | t], n), do: flips([g, f, e, d, c, b, a, 7 | t], n + 1)
  defp flips([8, a, b, c, d, e, f, g, h | t], n), do: flips([h, g, f, e, d, c, b, a, 8 | t], n + 1)
  defp flips([9, a, b, c, d, e, f, g, h, i | t], n), do: flips([i, h, g, f, e, d, c, b, a, 9 | t], n + 1)
  defp flips([10, a, b, c, d, e, f, g, h, i, j | t], n), do: flips([j, i, h, g, f, e, d, c, b, a, 10 | t], n + 1)
  defp flips([11, a, b, c, d, e, f, g, h, i, j, k | t], n), do: flips([k, j, i, h, g, f, e, d, c, b, a, 11 | t], n + 1)
  defp flips([k | _] = p, n) do
    {h, t} = rev_take(p, k + 1, [])
    flips(:lists.reverse(h, t), n + 1)
  end

  defp rev_take(t, 0, acc), do: {:lists.reverse(acc), t}
  defp rev_take([x | t], k, acc), do: rev_take(t, k - 1, [x | acc])

  defp rot1([a, b | t]), do: [b, a | t]
  defp rot_r([a, b, c | t], 2), do: [b, c, a | t]
  defp rot_r([a, b, c, d | t], 3), do: [b, c, d, a | t]
  defp rot_r([a, b, c, d, e | t], 4), do: [b, c, d, e, a | t]
  defp rot_r([a, b, c, d, e, f | t], 5), do: [b, c, d, e, f, a | t]
  defp rot_r([a, b, c, d, e, f, g | t], 6), do: [b, c, d, e, f, g, a | t]
  defp rot_r([a, b, c, d, e, f, g, h | t], 7), do: [b, c, d, e, f, g, h, a | t]
  defp rot_r([a, b, c, d, e, f, g, h, i | t], 8), do: [b, c, d, e, f, g, h, i, a | t]
  defp rot_r([a, b, c, d, e, f, g, h, i, j | t], 9), do: [b, c, d, e, f, g, h, i, j, a | t]
  defp rot_r([a, b, c, d, e, f, g, h, i, j, k | t], 10), do: [b, c, d, e, f, g, h, i, j, k, a | t]
  defp rot_r([a, b, c, d, e, f, g, h, i, j, k, l | t], 11), do: [b, c, d, e, f, g, h, i, j, k, l, a | t]
  defp rot_r([a | t], r), do: rot_gen(t, r, a)

  defp rot_gen(t, 0, a), do: [a | t]
  defp rot_gen([x | t], r, a), do: [x | rot_gen(t, r - 1, a)]

  defp advance(_p, c, r, n) when r == n, do: :done
  defp advance(p, c, r, n) do
    p2 = rot_r(p, r)
    k = elem(c, r) + 1
    if k <= r do
      {p2, put_elem(c, r, k)}
    else
      advance(p2, put_elem(c, r, 0), r + 1, n)
    end
  end

  defp loop(p, c, n, sum, best) do
    f0 = flips(p, 0)
    sum1 = sum + f0
    best1 = if f0 > best, do: f0, else: best
    p1 = rot1(p)
    f1 = flips(p1, 0)
    sum2 = sum1 - f1
    best2 = if f1 > best1, do: f1, else: best1
    case advance(rot1(p1), c, 2, n) do
      :done -> {sum2, best2}
      {p2, c2} -> loop(p2, c2, n, sum2, best2)
    end
  end

  def main(args) do
    n = case args do [a | _] -> String.to_integer(a); _ -> 7 end
    {sum, best} =
      cond do
        n <= 1 -> {0, 0}
        true -> loop(:lists.seq(0, n - 1), Tuple.duplicate(0, n), n, 0, 0)
      end
    IO.binwrite([Integer.to_string(sum), "\nPfannkuchen(", Integer.to_string(n), ") = ", Integer.to_string(best), ?\n])
  end
end
