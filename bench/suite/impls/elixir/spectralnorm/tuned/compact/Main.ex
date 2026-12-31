defmodule Main do
  defp mul(x, tr) do
    n = tuple_size(x) - 1
    for i <- 0..n do
      Enum.reduce(0..n, 0.0, fn j, s ->
        k = i + j
        s + elem(x, j) / (div(k * (k + 1), 2) + if(tr, do: j, else: i) + 1)
      end)
    end
    |> List.to_tuple()
  end

  defp ata(x), do: x |> mul(false) |> mul(true)
  defp dot(x, y), do: Enum.reduce(0..(tuple_size(x) - 1), 0.0, fn i, s -> s + elem(x, i) * elem(y, i) end)

  def main(args) do
    n = case args do [a | _] -> String.to_integer(a); _ -> 100 end
    {u, v} = Enum.reduce(1..10, {Tuple.duplicate(1.0, n), nil}, fn _, {u, _} -> v = ata(u); {ata(v), v} end)
    IO.binwrite(:io_lib.format("~.9f~n", [:math.sqrt(dot(u, v) / dot(v, v))]))
  end
end
