defmodule Main do
  @pairs Enum.zip(~c"ABCDGHKMNRSTUVWY", ~c"TVGHCDMKNYSAABWR")
  @complement Map.new(@pairs ++ Enum.map(@pairs, fn {c, v} -> {c + 32, v} end))

  defp rows(parts) do
    seq = parts |> Enum.reverse() |> IO.iodata_to_binary()

    for stop <- byte_size(seq)..1//-60 do
      first = max(0, stop - 60)

      line =
        for i <- (stop - 1)..first//-1 do
          c = :binary.at(seq, i)
          Map.get(@complement, c, c)
        end

      [line, ?\n]
    end
  end

  defp sections("", parts, out), do: Enum.reverse([rows(parts) | out])

  defp sections(data, parts, out) do
    {size, ending} =
      case :binary.match(data, ["\r\n", "\r", "\n"]) do
        :nomatch -> {byte_size(data), 0}
        match -> match
      end

    <<line::binary-size(^size), eol::binary-size(^ending), rest::binary>> = data

    case line do
      <<?>, _::binary>> -> sections(rest, [], [[line, eol], rows(parts) | out])
      _ -> sections(rest, [line | parts], out)
    end
  end

  def main(_) do
    input =
      case IO.binread(:stdio, :eof) do
        :eof -> ""
        data -> data
      end

    Benchmark.run(fn -> sections(input, [], []) end)
  end
end
