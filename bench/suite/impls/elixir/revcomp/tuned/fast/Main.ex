defmodule Main do
  @comp_map Map.new(Enum.zip(~c"ABCDGHKMNRSTUVWYabcdghkmnrstuvwy", ~c"TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR"))
  @tbl List.to_tuple(for i <- 0..255, do: Map.get(@comp_map, i, i))

  defp line60(_seq, _pos, 0, acc), do: <<acc::binary, ?\n>>

  defp line60(seq, pos, k, acc) do
    c0 = elem(@tbl, :binary.at(seq, pos))
    c1 = elem(@tbl, :binary.at(seq, pos - 1))
    c2 = elem(@tbl, :binary.at(seq, pos - 2))
    c3 = elem(@tbl, :binary.at(seq, pos - 3))
    c4 = elem(@tbl, :binary.at(seq, pos - 4))
    c5 = elem(@tbl, :binary.at(seq, pos - 5))
    line60(seq, pos - 6, k - 1, <<acc::binary, c0, c1, c2, c3, c4, c5>>)
  end

  defp line_rem(_seq, _pos, 0, acc), do: <<acc::binary, ?\n>>

  defp line_rem(seq, pos, m, acc) do
    c = elem(@tbl, :binary.at(seq, pos))
    line_rem(seq, pos - 1, m - 1, <<acc::binary, c>>)
  end

  defp emit_lines(_seq, pos, out) when pos <= 0, do: out

  defp emit_lines(seq, pos, out) when pos >= 60 do
    emit_lines(seq, pos - 60, [line60(seq, pos - 1, 10, <<>>) | out])
  end

  defp emit_lines(seq, pos, out) do
    [line_rem(seq, pos - 1, pos, <<>>) | out]
  end

  defp flush([], out), do: out

  defp flush(parts, out) do
    seq = parts |> :lists.reverse() |> IO.iodata_to_binary()
    emit_lines(seq, byte_size(seq), out)
  end

  defp sections(data, len, pos, parts, out, _cp) when pos >= len do
    :lists.reverse(flush(parts, out))
  end

  defp sections(data, len, pos, parts, out, cp) do
    {eol_pos, eol_len} =
      case :binary.match(data, cp, scope: {pos, len - pos}) do
        :nomatch -> {len, 0}
        m -> m
      end

    line_len = eol_pos - pos
    next_pos = eol_pos + eol_len

    if line_len > 0 and :binary.at(data, pos) == ?> do
      out1 = flush(parts, out)
      hdr = binary_part(data, pos, line_len + eol_len)
      sections(data, len, next_pos, [], [hdr | out1], cp)
    else
      parts1 = if line_len > 0, do: [binary_part(data, pos, line_len) | parts], else: parts
      sections(data, len, next_pos, parts1, out, cp)
    end
  end

  def main(_) do
    data = case IO.binread(:stdio, :eof) do :eof -> ""; d -> d end
    cp = :binary.compile_pattern(["\r\n", "\r", "\n"])
    IO.binwrite(sections(data, byte_size(data), 0, [], [], cp))
  end
end
