defmodule Main do
  @pairs Enum.zip(~c"ABCDGHKMNRSTUVWY", ~c"TVGHCDMKNYSAABWR")
  @complement Map.new(@pairs ++ Enum.map(@pairs, fn {c, v} -> {c + 32, v} end))

  defp section(data) do
    [header, dna] = :binary.split(data, "\n")
    seq = :binary.replace(dna, ["\r", "\n"], "", [:global])

    rows =
      for stop <- byte_size(seq)..1//-60 do
        first = max(0, stop - 60)
        line = for i <- (stop - 1)..first//-1, do: Map.fetch!(@complement, :binary.at(seq, i))
        [line, ?\n]
      end

    [">", header, "\n", rows]
  end

  def main(_) do
    input = IO.binread(:stdio, :eof)

    Benchmark.run(fn ->
      input |> :binary.split(">", [:global, :trim_all]) |> Enum.map(&section/1)
    end)
  end
end
