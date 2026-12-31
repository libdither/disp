defmodule Main do
  defp digits(0, _, _, _, _, result), do: Enum.reverse(result)

  defp digits(n, k, acc, num, den, result) do
    factor = 2 * k + 1
    a = (acc + 2 * num) * factor
    b = num * k
    d = den * factor

    if a >= b and div(3 * b + a, d) == div(4 * b + a, d) do
      digit = div(3 * b + a, d)
      digits(n - 1, k + 1, (a - d * digit) * 10, b * 10, d, [digit + ?0 | result])
    else
      digits(n, k + 1, a, b, d, result)
    end
  end

  def main(args) do
    n = Benchmark.number(args, 30)

    Benchmark.run(fn ->
      digits(n, 1, 0, 1, 1, [])
      |> Enum.chunk_every(10)
      |> Enum.with_index(1)
      |> Enum.map(fn {row, i} -> [row, :binary.copy(" ", 10 - length(row)), "\t:#{min(n, i * 10)}\n"] end)
    end)
  end
end
