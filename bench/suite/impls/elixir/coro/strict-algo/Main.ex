defmodule Main do
  defp sieve(0, _source, lines), do: Enum.reverse(lines)

  defp sieve(n, source, lines) do
    {prime, rest} = source.()
    sieve(n - 1, filter(rest, prime), ["#{prime}\n" | lines])
  end

  defp integers(i), do: fn -> {i, integers(i + 1)} end
  defp filter(source, p), do: fn -> next(source, p) end

  defp next(source, p) do
    {x, rest} = source.()
    if rem(x, p) == 0, do: next(rest, p), else: {x, filter(rest, p)}
  end

  def main(args) do
    n = Benchmark.number(args, 100)
    Benchmark.run(fn -> sieve(n, integers(2), []) end)
  end
end
