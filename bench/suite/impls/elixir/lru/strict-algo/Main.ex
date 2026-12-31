defmodule Main do
  import Bitwise
  @mask 0xffffffffffffffff

  # The sentinel links the least and most recently used entries.
  defp unlink(map, key) do
    {prev, next, _} = Map.fetch!(map, key)

    map
    |> Map.update!(prev, &put_elem(&1, 1, next))
    |> Map.update!(next, &put_elem(&1, 0, prev))
    |> Map.delete(key)
  end

  defp push(map, key, value) do
    {_, head, _} = map.root

    map
    |> Map.update!(head, &put_elem(&1, 0, key))
    |> Map.update!(:root, &put_elem(&1, 1, key))
    |> Map.put(key, {:root, head, value})
  end

  defp mix(sum, value), do: band(bxor(sum, value) * 1099511628211, @mask)
  defp finish(_, :root, sum), do: sum

  defp finish(map, k, sum) do
    {_, next, v} = Map.fetch!(map, k)
    finish(map, next, mix(sum, (k <<< 32) ||| v))
  end

  defp step(i, {map, state, sum, hits, misses, evictions}) do
    s = band(state * 6364136223846793005 + 1442695040888963407, @mask)
    k = band(s >>> 16, 511)
    get = rem(s >>> 32, 10) < 6

    case Map.get(map, k) do
      nil when get ->
        {map, s, mix(sum, k + 1), hits, misses + 1, evictions}

      {_, _, v} when get ->
        {map |> unlink(k) |> push(k, v), s, mix(sum, v), hits + 1, misses, evictions}

      item ->
        {rest, evicted} =
          cond do
            item != nil -> {unlink(map, k), 0}
            map_size(map) == 257 -> {unlink(map, elem(map.root, 0)), 1}
            true -> {map, 0}
          end

        v = band(bxor(s >>> 8, i), 0xffffffff)
        {push(rest, k, v), s, sum, hits, misses, evictions + evicted}
    end
  end

  def main(args) do
    n = Benchmark.number(args, 2000)

    Benchmark.run(fn ->
      init = {%{root: {:root, :root, 0}}, 0x123456789abcdef0, 0xcbf29ce484222325, 0, 0, 0}
      {map, _, sum, hits, misses, evictions} = Enum.reduce(0..(n - 1)//1, init, &step/2)
      hash = finish(map, elem(map.root, 1), sum)
      "#{hits} #{misses} #{evictions} #{map_size(map) - 1} #{Benchmark.hex(hash)}\n"
    end)
  end
end
