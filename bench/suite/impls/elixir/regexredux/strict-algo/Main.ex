defmodule Main do
  import Bitwise

  @patterns [
    "agggtaaa|tttaccct", "[cgt]gggtaaa|tttaccc[acg]", "a[act]ggtaaa|tttacc[agt]t",
    "ag[act]gtaaa|tttac[agt]ct", "agg[act]taaa|ttta[agt]cct", "aggg[acg]aaa|ttt[cgt]ccct",
    "agggt[cgt]aa|tt[acg]accct", "agggta[cgt]a|t[acg]taccct", "agggtaa[cgt]|[acg]ttaccct"
  ]

  defp base(c) when c in [?a, ?A], do: 0
  defp base(c) when c in [?c, ?C], do: 1
  defp base(c) when c in [?g, ?G], do: 2
  defp base(c) when c in [?t, ?T], do: 3
  defp base(_), do: nil

  defp variants(dna) do
    table =
      Enum.reduce([~c"AGGGTAAA", ~c"TTTACCCT"], %{}, fn word, table ->
        key = Enum.reduce(word, 0, fn c, acc -> acc * 4 + base(c) end)

        for i <- 0..7, d <- 1..3, into: Map.put(table, key, 0) do
          {bxor(key, d <<< (2 * i)), if(hd(word) == ?A, do: 8 - i, else: i + 1)}
        end
      end)

    {_, _, _, counts} =
      for <<c <- dna>>, reduce: {0, 0, 0, Tuple.duplicate({0, 0}, 9)} do
        {prev, valid, i, counts} ->
          case base(c) do
            nil -> {0, 0, i + 1, counts}
            code ->
              win = band(prev * 4 + code, 65535)
              p = Map.get(table, win)

              next =
                if valid >= 7 and p != nil do
                  {n, stop} = elem(counts, p)
                  if i - 7 >= stop, do: put_elem(counts, p, {n + 1, i + 1}), else: counts
                else
                  counts
                end

              {win, valid + 1, i + 1, next}
          end
      end

    Enum.zip_with(@patterns, Tuple.to_list(counts), fn p, {n, _} -> "#{p} #{n}\n" end)
  end

  defp bars(<<"|", c, rest::binary>>, out) when c != ?| do
    case :binary.match(rest, "|") do
      {i, 1} -> bars(binary_part(rest, i + 1, byte_size(rest) - i - 1), <<out::binary, ?->>)
      :nomatch -> <<out::binary, ?|, c, rest::binary>>
    end
  end

  defp bars(<<c, rest::binary>>, out), do: bars(rest, <<out::binary, c>>)
  defp bars("", out), do: out

  def main(_) do
    input = IO.binread(:stdio, :eof)

    Benchmark.run(fn ->
      dna =
        input |> :binary.split("\n", [:global]) |> Enum.reject(&String.starts_with?(&1, ">"))
        |> IO.iodata_to_binary()

      # The only angle-bracketed strings in FASTA are the three replacements.
      final =
        dna
        |> :binary.replace(["tHaN", "tHat"], "<4>", [:global])
        |> :binary.replace(["aND", "caN", "HaD", "HaS", "WaS"], "<3>", [:global])
        |> :binary.replace(["aN", "aS", "at", "BY"], "<2>", [:global])
        |> :binary.replace(["<4>", "<3>", "<2>"], "|", [:global])
        |> bars("")

      [variants(dna), "\n#{byte_size(input)}\n#{byte_size(dna)}\n#{byte_size(final)}\n"]
    end)
  end
end
