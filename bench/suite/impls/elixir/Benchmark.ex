defmodule Benchmark do
  def number([], default), do: default
  def number([arg | _], _), do: String.to_integer(arg)

  def run(solve) do
    iters = String.to_integer(System.get_env("BENCH_ITERS", "0"))

    for i <- 1..max(1, iters) do
      start = System.monotonic_time(:nanosecond)
      result = solve.()
      elapsed = System.monotonic_time(:nanosecond) - start
      if iters > 0, do: IO.puts(:stderr, "ITER_NS #{elapsed}")
      if i >= iters, do: IO.binwrite(result)
    end

    :ok
  end

  def hex(n), do: n |> Integer.to_string(16) |> String.downcase() |> String.pad_leading(16, "0")
end
