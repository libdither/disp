defmodule Main do
  @comp Map.new(Enum.zip(~c"ABCDGHKMNRSTUVWYabcdghkmnrstuvwy", ~c"TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR"))

  defp flush(parts) do
    seq = parts |> Enum.reverse() |> IO.iodata_to_binary()
    for stop <- byte_size(seq)..1//-60 do
      [for(i <- (stop - 1)..max(0, stop - 60)//-1, do: (c = :binary.at(seq, i); Map.get(@comp, c, c))), ?\n]
    end
  end

  defp run("", parts, out, _cp), do: Enum.reverse([flush(parts) | out])
  defp run(data, parts, out, cp) do
    {sz, eol_sz} = case :binary.match(data, cp) do :nomatch -> {byte_size(data), 0}; m -> m end
    <<line::binary-size(^sz), eol::binary-size(^eol_sz), rest::binary>> = data
    case line do
      <<?>, _::binary>> -> run(rest, [], [[line, eol], flush(parts) | out], cp)
      _ -> run(rest, [line | parts], out, cp)
    end
  end

  def main(_) do
    data = case IO.binread(:stdio, :eof) do :eof -> ""; d -> d end
    IO.binwrite(run(data, [], [], :binary.compile_pattern(["\r\n", "\r", "\n"])))
  end
end
