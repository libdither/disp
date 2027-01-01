defmodule Main do
  import Bitwise

  defp px(cr, ci, zr, zi, k) when is_float(cr) and is_float(ci) and is_float(zr) and is_float(zi) do
    rr = zr * zr
    ii = zi * zi
    if rr + ii > 4.0 do
      0
    else
      if k == 1 do
        1
      else
        zr1 = rr - ii + cr
        zi1 = (zr + zr) * zi + ci
        rr1 = zr1 * zr1
        ii1 = zi1 * zi1
        if rr1 + ii1 > 4.0 do
          0
        else
          if k == 2 do
            1
          else
            px(cr, ci, rr1 - ii1 + cr, (zr1 + zr1) * zi1 + ci, k - 2)
          end
        end
      end
    end
  end

  defp row_bytes(x, n, crs, ci, acc) when x + 8 <= n do
    c0 = elem(crs, x)
    c1 = elem(crs, x + 1)
    c2 = elem(crs, x + 2)
    c3 = elem(crs, x + 3)
    c4 = elem(crs, x + 4)
    c5 = elem(crs, x + 5)
    c6 = elem(crs, x + 6)
    c7 = elem(crs, x + 7)

    byte =
      (px(c0, ci, c0, ci, 50) <<< 7) |||
        (px(c1, ci, c1, ci, 50) <<< 6) |||
        (px(c2, ci, c2, ci, 50) <<< 5) |||
        (px(c3, ci, c3, ci, 50) <<< 4) |||
        (px(c4, ci, c4, ci, 50) <<< 3) |||
        (px(c5, ci, c5, ci, 50) <<< 2) |||
        (px(c6, ci, c6, ci, 50) <<< 1) |||
        px(c7, ci, c7, ci, 50)

    row_bytes(x + 8, n, crs, ci, <<acc::binary, byte>>)
  end

  defp row_bytes(x, n, _crs, _ci, acc) when x == n, do: acc

  defp row_bytes(x, n, crs, ci, acc) do
    byte = row_tail(x, n, crs, ci, 0, 7)
    <<acc::binary, byte>>
  end

  defp row_tail(x, n, _crs, _ci, bits, _shift) when x == n, do: bits

  defp row_tail(x, n, crs, ci, bits, shift) do
    cr = elem(crs, x)
    row_tail(x + 1, n, crs, ci, bits ||| (px(cr, ci, cr, ci, 50) <<< shift), shift - 1)
  end

  defp rows(y, n, _scale, _crs, acc) when y == n, do: :lists.reverse(acc)

  defp rows(y, n, scale, crs, acc) do
    ci = y * scale - 1.0
    rows(y + 1, n, scale, crs, [row_bytes(0, n, crs, ci, <<>>) | acc])
  end

  defp make_crs(x, n, _scale, acc) when x == n, do: acc |> :lists.reverse() |> List.to_tuple()
  defp make_crs(x, n, scale, acc), do: make_crs(x + 1, n, scale, [x * scale - 1.5 | acc])

  def main(args) do
    n = case args do [a | _] -> String.to_integer(a); _ -> 200 end
    scale = 2.0 / n
    crs = make_crs(0, n, scale, [])
    IO.binwrite(["P4\n", Integer.to_string(n), " ", Integer.to_string(n), "\n", rows(0, n, scale, crs, [])])
  end
end
