defmodule Main do
  @alu "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" <>
       "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" <>
       "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" <>
       "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

  defp pick([{c, p} | _], r) when r < p, do: c
  defp pick([_ | t], r), do: pick(t, r)

  defp rnd(n, s, cs, ps) do
    tbl = Enum.zip(cs, Enum.scan(ps, &+/2))
    Enum.map_reduce(1..n//1, s, fn i, st ->
      ns = rem(st * 3877 + 29573, 139968)
      c = pick(tbl, ns / 139968.0)
      {if(rem(i, 60) == 0 or i == n, do: [c, ?\n], else: c), ns}
    end)
  end

  def main(args) do
    n = case args do [a | _] -> String.to_integer(a); _ -> 1000 end
    rep = for i <- 0..(2 * n - 1)//60 do
      [binary_part(@alu <> @alu, rem(i, byte_size(@alu)), min(60, 2 * n - i)), ?\n]
    end
    {iub, s} = rnd(3 * n, 42, ~c"acgtBDHKMNRSVWY", [0.27, 0.12, 0.12, 0.27 | List.duplicate(0.02, 11)])
    {hs, _} = rnd(5 * n, s, ~c"acgt", [0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008])
    IO.binwrite([">ONE Homo sapiens alu\n", rep, ">TWO IUB ambiguity codes\n", iub, ">THREE Homo sapiens frequency\n", hs])
  end
end
