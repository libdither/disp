defmodule Main do
  import Bitwise

  defp build(depth), do: build(depth, 0)
  defp build(0, index), do: {:leaf, index}
  defp build(d, index), do: {build(d - 1, 2 * index), build(d - 1, 2 * index + 1)}

  defp check({:leaf, _}), do: 1
  defp check({l, r}), do: 1 + check(l) + check(r)

  def main(args) do
    depth = max(6, Benchmark.number(args, 10))

    Benchmark.run(fn ->
      stretch = check(build(depth + 1))
      long = build(depth)

      rows =
        for d <- 4..depth//2 do
          count = 1 <<< (depth - d + 4)
          total = Enum.reduce(1..count, 0, fn _, acc -> acc + check(build(d)) end)
          "#{count}\t trees of depth #{d}\t check: #{total}\n"
        end

      [
        "stretch tree of depth #{depth + 1}\t check: #{stretch}\n",
        rows,
        "long lived tree of depth #{depth}\t check: #{check(long)}\n"
      ]
    end)
  end
end
