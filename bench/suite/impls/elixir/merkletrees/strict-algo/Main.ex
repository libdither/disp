defmodule Main do
  import Bitwise
  @mask 0xffffffffffffffff

  defp mix(x) do
    a = band(bxor(x, x >>> 30) * 0xbf58476d1ce4e5b9, @mask)
    b = band(bxor(a, a >>> 27) * 0x94d049bb133111eb, @mask)
    bxor(b, b >>> 31)
  end

  defp combine({l, _, _}, {r, _, _}) do
    rot = band(r <<< 17, @mask) ||| (r >>> 47)
    mix(bxor(bxor(l, rot), 0xd1b54a32d192ed03))
  end

  defp build(0, i), do: {mix(bxor(i, 0x9e3779b97f4a7c15)), nil, nil}

  defp build(d, i) do
    left = build(d - 1, i * 2)
    right = build(d - 1, i * 2 + 1)
    {combine(left, right), left, right}
  end

  defp verify({_, nil, nil}), do: 1

  defp verify({hash, left, right}) do
    l = verify(left)
    r = verify(right)
    if l > 0 and r > 0 and hash == combine(left, right), do: 1 + l + r, else: 0
  end

  def main(args) do
    depth = Benchmark.number(args, 10)

    Benchmark.run(fn ->
      {hash, _, _} = tree = build(depth, 0)
      "#{Benchmark.hex(hash)} #{verify(tree)}\n"
    end)
  end
end
