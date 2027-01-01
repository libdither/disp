defmodule Main do
  import Bitwise

  defp build(0), do: nil
  defp build(d), do: {build(d - 1), build(d - 1)}

  defp check(nil), do: 1
  defp check({{ll, lr}, {rl, rr}}), do: 3 + check(ll) + check(lr) + check(rl) + check(rr)
  defp check({l, r}), do: 1 + check(l) + check(r)

  defp sum_trees(0, _d, acc), do: acc
  defp sum_trees(k, d, acc), do: sum_trees(k - 1, d, acc + check(build(d)))

  defp depths(d, m, acc) when d > m, do: Enum.reverse(acc)

  defp depths(d, m, acc) do
    n = 1 <<< (m - d + 4)
    total = sum_trees(n, d, 0)
    line = [Integer.to_string(n), "\t trees of depth ", Integer.to_string(d), "\t check: ", Integer.to_string(total), ?\n]
    depths(d + 2, m, [line | acc])
  end

  def main(args) do
    n = case args do [a | _] -> String.to_integer(a); _ -> 10 end
    m = max(6, n)
    stretch = check(build(m + 1))
    long = build(m)
    rows = depths(4, m, [])

    IO.binwrite([
      "stretch tree of depth ", Integer.to_string(m + 1), "\t check: ", Integer.to_string(stretch), ?\n,
      rows,
      "long lived tree of depth ", Integer.to_string(m), "\t check: ", Integer.to_string(check(long)), ?\n
    ])
  end
end
