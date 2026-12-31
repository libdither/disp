defmodule Main do
  import Bitwise

  defp item(i) do
    opt = if rem(i, 5) == 0, do: "null", else: Integer.to_string(rem(i * 17 + 3, 1000))
    tags = "#{rem(i, 7)},#{rem(i + 1, 7)},#{rem(i + 2, 7)}"
    score = rem(i * 37 + 11, 10000)

    ~s({"id":#{i},"active":#{rem(i, 2) == 0},"name":"item_#{i}","tags":[#{tags}],"meta":{"score":#{score},"opt":#{opt}}})
  end

  defp generate(n) do
    items = Enum.map_join(0..(n - 1)//1, ",", &item/1)
    ~s({"items":[#{items}],"count":#{n}})
  end

  defp parse(<<"null", rest::binary>>), do: {nil, rest}
  defp parse(<<"true", rest::binary>>), do: {true, rest}
  defp parse(<<"false", rest::binary>>), do: {false, rest}
  defp parse(<<?{, rest::binary>>), do: object(rest, [])
  defp parse(<<?[, rest::binary>>), do: array(rest, [])

  defp parse(<<?", rest::binary>>) do
    [s, tail] = :binary.split(rest, "\"")
    {s, tail}
  end

  defp parse(input), do: Integer.parse(input)

  defp object(<<?}, rest::binary>>, fields), do: {{:obj, Enum.reverse(fields)}, rest}

  defp object(input, fields) do
    {key, <<?:, tail::binary>>} = parse(input)
    {value, rest} = parse(tail)
    object(skip_comma(rest), [{key, value} | fields])
  end

  defp array(<<?], rest::binary>>, items), do: {{:arr, Enum.reverse(items)}, rest}

  defp array(input, items) do
    {value, rest} = parse(input)
    array(skip_comma(rest), [value | items])
  end

  defp skip_comma(<<?,, rest::binary>>), do: rest
  defp skip_comma(rest), do: rest

  defp walk({:obj, fields}, {n, sum}) do
    Enum.reduce(fields, {n + 1, sum}, fn {_, v}, acc -> walk(v, acc) end)
  end

  defp walk({:arr, xs}, {n, sum}), do: Enum.reduce(xs, {n + 1, sum}, &walk/2)
  defp walk(x, {n, sum}) when is_integer(x), do: {n + 1, sum + x}
  defp walk(_, {n, sum}), do: {n + 1, sum}

  defp encode({:obj, fields}) do
    body = Enum.map_intersperse(fields, ?,, fn {k, v} -> [encode(k), ?:, encode(v)] end)
    [?{, body, ?}]
  end

  defp encode({:arr, xs}), do: [?[, Enum.map_intersperse(xs, ?,, &encode/1), ?]]
  defp encode(s) when is_binary(s), do: [?", s, ?"]
  defp encode(nil), do: "null"
  defp encode(x), do: to_string(x)

  def main(args) do
    n = Benchmark.number(args, 50)

    Benchmark.run(fn ->
      source = generate(n)
      {tree, ""} = parse(source)
      {nodes, sum} = walk(tree, {0, 0})
      text = IO.iodata_to_binary(encode(tree))
      if text != source, do: raise("roundtrip mismatch")

      hash =
        for <<c <- text>>, reduce: 0xcbf29ce484222325 do
          h -> band(bxor(h, c) * 1099511628211, 0xffffffffffffffff)
        end

      "#{byte_size(text)} #{nodes} #{sum} #{Benchmark.hex(hash)}\n"
    end)
  end
end
