defmodule Main do
  @alu "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" <>
         "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" <>
         "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" <>
         "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

  defp pick([{c, p} | _], r) when r < p, do: c
  defp pick([_ | rest], r), do: pick(rest, r)

  defp random(count, seed, letters, probs) do
    table = Enum.zip(String.to_charlist(letters), Enum.scan(probs, &+/2))

    Enum.map_reduce(1..count//1, seed, fn i, state ->
      s = rem(state * 3877 + 29573, 139968)
      c = pick(table, s / 139968.0)
      {if(rem(i, 60) == 0 or i == count, do: [c, ?\n], else: c), s}
    end)
  end

  def main(args) do
    n = Benchmark.number(args, 1000)

    Benchmark.run(fn ->
      repeated =
        for i <- 0..(2 * n - 1)//60 do
          len = min(60, 2 * n - i)
          [binary_part(@alu <> @alu, rem(i, byte_size(@alu)), len), ?\n]
        end

      {iub, seed} =
        random(3 * n, 42, "acgtBDHKMNRSVWY", [0.27, 0.12, 0.12, 0.27] ++ List.duplicate(0.02, 11))

      {human, _} =
        random(5 * n, seed, "acgt", [0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008])

      [
        ">ONE Homo sapiens alu\n", repeated,
        ">TWO IUB ambiguity codes\n", iub,
        ">THREE Homo sapiens frequency\n", human
      ]
    end)
  end
end
