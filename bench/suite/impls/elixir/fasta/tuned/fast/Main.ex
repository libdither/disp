defmodule Main do
  @im 139968
  @ia 3877
  @ic 29573

  @alu "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" <>
       "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" <>
       "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" <>
       "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
  @alu_len byte_size(@alu)
  @alu_ext @alu <> binary_part(@alu, 0, 60)

  defp adjust_up(lim, cum) when lim < @im and lim / @im < cum, do: adjust_up(lim + 1, cum)
  defp adjust_up(lim, _cum), do: lim

  defp adjust_dn(lim, cum) when lim > 0 and (lim - 1) / @im >= cum, do: adjust_dn(lim - 1, cum)
  defp adjust_dn(lim, _cum), do: lim

  defp build_lut(table), do: build_lut(table, 0.0, 0, [])

  defp build_lut([], _cum, _prev, acc), do: acc |> Enum.reverse() |> IO.iodata_to_binary()

  defp build_lut([{ch, p} | rest], cum, prev, acc) do
    ncum = cum + p
    last =
      case rest do
        [] -> @im
        _ -> min(@im, trunc(ncum * @im) |> adjust_up(ncum) |> adjust_dn(ncum))
      end

    if last > prev do
      build_lut(rest, ncum, last, [:binary.copy(<<ch>>, last - prev) | acc])
    else
      build_lut(rest, ncum, prev, acc)
    end
  end

  defp repeat(rem, _pos, acc) when rem <= 0, do: :lists.reverse(acc)

  defp repeat(rem, pos, acc) when rem >= 60 do
    chunk = binary_part(@alu_ext, pos, 60)
    npos = pos + 60
    npos = if npos >= @alu_len, do: npos - @alu_len, else: npos
    repeat(rem - 60, npos, [[chunk, ?\n] | acc])
  end

  defp repeat(rem, pos, acc) do
    :lists.reverse([[binary_part(@alu_ext, pos, rem), ?\n] | acc])
  end

  defp line60(lut, s, 0, acc), do: {<<acc::binary, ?\n>>, s}

  defp line60(lut, s0, k, acc) do
    s1 = rem(s0 * @ia + @ic, @im)
    s2 = rem(s1 * @ia + @ic, @im)
    s3 = rem(s2 * @ia + @ic, @im)
    s4 = rem(s3 * @ia + @ic, @im)
    s5 = rem(s4 * @ia + @ic, @im)
    s6 = rem(s5 * @ia + @ic, @im)
    b1 = :binary.at(lut, s1)
    b2 = :binary.at(lut, s2)
    b3 = :binary.at(lut, s3)
    b4 = :binary.at(lut, s4)
    b5 = :binary.at(lut, s5)
    b6 = :binary.at(lut, s6)
    line60(lut, s6, k - 1, <<acc::binary, b1, b2, b3, b4, b5, b6>>)
  end

  defp line_rem(_lut, s, 0, acc), do: {<<acc::binary, ?\n>>, s}

  defp line_rem(lut, s0, m, acc) do
    s1 = rem(s0 * @ia + @ic, @im)
    b = :binary.at(lut, s1)
    line_rem(lut, s1, m - 1, <<acc::binary, b>>)
  end

  defp random(_lut, rem, s, acc) when rem <= 0, do: {:lists.reverse(acc), s}

  defp random(lut, rem, s, acc) when rem >= 60 do
    {line, ns} = line60(lut, s, 10, <<>>)
    random(lut, rem - 60, ns, [line | acc])
  end

  defp random(lut, rem, s, acc) do
    {line, ns} = line_rem(lut, s, rem, <<>>)
    {:lists.reverse([line | acc]), ns}
  end

  def main(args) do
    n = case args do [a | _] -> String.to_integer(a); _ -> 1000 end

    iub_lut =
      build_lut([
        {?a, 0.27}, {?c, 0.12}, {?g, 0.12}, {?t, 0.27},
        {?B, 0.02}, {?D, 0.02}, {?H, 0.02}, {?K, 0.02},
        {?M, 0.02}, {?N, 0.02}, {?R, 0.02}, {?S, 0.02},
        {?V, 0.02}, {?W, 0.02}, {?Y, 0.02}
      ])

    hs_lut =
      build_lut([
        {?a, 0.3029549426680}, {?c, 0.1979883004921},
        {?g, 0.1975473066391}, {?t, 0.3015094502008}
      ])

    rep = repeat(2 * n, 0, [])
    {iub, s1} = random(iub_lut, 3 * n, 42, [])
    {hs, _} = random(hs_lut, 5 * n, s1, [])

    IO.binwrite([
      ">ONE Homo sapiens alu\n", rep,
      ">TWO IUB ambiguity codes\n", iub,
      ">THREE Homo sapiens frequency\n", hs
    ])
  end
end
