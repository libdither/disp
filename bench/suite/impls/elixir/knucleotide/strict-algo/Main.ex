defmodule Main do
  import Bitwise

  defp base(c) when c in [?a, ?A], do: 0
  defp base(c) when c in [?c, ?C], do: 1
  defp base(c) when c in [?g, ?G], do: 2
  defp base(c) when c in [?t, ?T], do: 3

  defp base(_), do: 4

  defp sequence(input) do
    input
    |> :binary.split(["\r", "\n"], [:global])
    |> Enum.drop_while(&(not String.starts_with?(&1, ">THREE")))
    |> Enum.drop(1)
    |> Enum.take_while(&(not String.starts_with?(&1, ">")))
    |> Enum.map(&String.trim/1)
    |> IO.iodata_to_binary()
  end

  defp frequencies(seq, k) do
    size = 1 <<< (2 * k)
    total = max(1, byte_size(seq) - k + 1)

    {_, _, counts} =
      for <<c <- seq>>, reduce: {0, 0, Tuple.duplicate(0, size)} do
        {_, _, counts} when c >= 4 -> {0, 0, counts}
        {prev, i, counts} ->
          key = band(prev * 4 + c, size - 1)
          next = if i + 1 >= k, do: put_elem(counts, key, elem(counts, key) + 1), else: counts
          {key, i + 1, next}
      end

    rows =
      0..(size - 1)
      |> Enum.sort_by(fn key -> {-elem(counts, key), key} end)
      |> Enum.map(fn key ->
        name = for i <- (k - 1)..0//-1, do: :binary.at("ACGT", band(key >>> (2 * i), 3))
        pct = div(200000 * elem(counts, key) + total, 2 * total)
        :io_lib.format("~s ~B.~3..0B~n", [name, div(pct, 1000), rem(pct, 1000)])
      end)

    [rows, "\n"]
  end

  defp query(seq, pattern) do
    k = byte_size(pattern)
    mask = (1 <<< (2 * k)) - 1
    target = for <<c <- pattern>>, reduce: 0 do
      key -> key * 4 + base(c)
    end

    {_, _, counts} =
      for <<c <- seq>>, reduce: {0, 0, %{}} do
        {_, _, counts} when c >= 4 -> {0, 0, counts}
        {prev, i, counts} ->
          key = band(prev * 4 + c, mask)
          next = if i + 1 >= k, do: Map.update(counts, key, 1, &(&1 + 1)), else: counts
          {key, i + 1, next}
      end

    "#{Map.get(counts, target, 0)}\t#{pattern}\n"
  end

  def main(_) do
    input =
      case IO.binread(:stdio, :eof) do
        :eof -> ""
        data -> data
      end

    Benchmark.run(fn ->
      dna = sequence(input)
      seq = for <<c <- dna>>, into: <<>>, do: <<base(c)>>
      queries = ["GGT", "GGTA", "GGTATT", "GGTATTTTAATT", "GGTATTTTAATTTATAGT"]
      [frequencies(seq, 1), frequencies(seq, 2), Enum.map(queries, &query(seq, &1))]
    end)
  end
end
