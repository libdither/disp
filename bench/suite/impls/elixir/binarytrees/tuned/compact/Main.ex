defmodule Main do
  import Bitwise

  defp tree(0), do: nil
  defp tree(d), do: {tree(d - 1), tree(d - 1)}

  defp check(nil), do: 1
  defp check({l, r}), do: 1 + check(l) + check(r)

  def main(args) do
    m = max(6, case args do [a | _] -> String.to_integer(a); _ -> 10 end)
    IO.puts("stretch tree of depth #{m + 1}\t check: #{check(tree(m + 1))}")
    long = tree(m)

    for d <- 4..m//2 do
      n = 1 <<< (m - d + 4)
      s = Enum.reduce(1..n, 0, fn _, a -> a + check(tree(d)) end)
      IO.puts("#{n}\t trees of depth #{d}\t check: #{s}")
    end

    IO.puts("long lived tree of depth #{m}\t check: #{check(long)}")
  end
end
