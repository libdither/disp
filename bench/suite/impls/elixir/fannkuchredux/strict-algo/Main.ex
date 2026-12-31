defmodule Main do
  defp flips([0 | _], n), do: n

  defp flips([k | _] = perm, n) do
    {head, tail} = Enum.split(perm, k + 1)
    flips(Enum.reverse(head, tail), n + 1)
  end

  defp rotate(_, counts, r) when r == tuple_size(counts), do: :done

  defp rotate([first | rest], counts, r) do
    {head, tail} = Enum.split(rest, r)
    perm = head ++ [first | tail]
    times = elem(counts, r) + 1

    if times <= r do
      {perm, put_elem(counts, r, times)}
    else
      rotate(perm, put_elem(counts, r, 0), r + 1)
    end
  end

  defp loop(perm, counts, sign, total, best) do
    n = flips(perm, 0)
    sum = total + sign * n
    largest = max(best, n)

    case rotate(perm, counts, 1) do
      :done -> {sum, largest}
      {p, c} -> loop(p, c, -sign, sum, largest)
    end
  end

  def main(args) do
    n = Benchmark.number(args, 7)

    Benchmark.run(fn ->
      {sum, best} = loop(Enum.to_list(0..(n - 1)), Tuple.duplicate(0, n), 1, 0, 0)
      "#{sum}\nPfannkuchen(#{n}) = #{best}\n"
    end)
  end
end
