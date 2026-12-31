defmodule Main do
  defp flips([0 | _], n), do: n
  defp flips([k | _] = p, n) do
    {h, t} = Enum.split(p, k + 1)
    flips(Enum.reverse(h, t), n + 1)
  end

  defp rot(_, c, r) when r == tuple_size(c), do: :done
  defp rot([a | t], c, r) do
    {h, rest} = Enum.split(t, r)
    p = h ++ [a | rest]
    k = elem(c, r) + 1
    if k <= r, do: {p, put_elem(c, r, k)}, else: rot(p, put_elem(c, r, 0), r + 1)
  end

  defp run(p, c, s, sum, best) do
    f = flips(p, 0)
    sum = sum + s * f
    best = max(best, f)
    case rot(p, c, 1) do
      :done -> {sum, best}
      {p, c} -> run(p, c, -s, sum, best)
    end
  end

  def main(args) do
    n = case args do [a | _] -> String.to_integer(a); _ -> 7 end
    {sum, best} = if n <= 1, do: {0, 0}, else: run(Enum.to_list(0..(n - 1)), Tuple.duplicate(0, n), 1, 0, 0)
    IO.puts("#{sum}\nPfannkuchen(#{n}) = #{best}")
  end
end
