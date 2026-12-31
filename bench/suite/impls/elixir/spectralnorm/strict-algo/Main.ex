defmodule Main do
  defp multiply(x, transposed) do
    n = tuple_size(x)

    for i <- 0..(n - 1) do
      Enum.reduce(0..(n - 1), 0.0, fn j, sum ->
        k = i + j
        den = div(k * (k + 1), 2) + if(transposed, do: j, else: i) + 1
        sum + 1.0 / den * elem(x, j)
      end)
    end
    |> List.to_tuple()
  end

  defp ata(x), do: x |> multiply(false) |> multiply(true)

  defp dot(x, y) do
    Enum.reduce(0..(tuple_size(x) - 1), 0.0, fn i, sum -> sum + elem(x, i) * elem(y, i) end)
  end

  def main(args) do
    n = Benchmark.number(args, 100)

    Benchmark.run(fn ->
      {u, v} =
        Enum.reduce(1..10, {Tuple.duplicate(1.0, n), nil}, fn _, {u, _} ->
          v = ata(u)
          {ata(v), v}
        end)

      :io_lib.format("~.9f~n", [:math.sqrt(dot(u, v) / dot(v, v))])
    end)
  end
end
