defmodule Main do
  import Bitwise

  defp px(_cr, _ci, _zr, _zi, 0), do: 1
  defp px(cr, ci, zr, zi, k) do
    rr = zr * zr
    ii = zi * zi
    if rr + ii > 4.0, do: 0, else: px(cr, ci, rr - ii + cr, (zr + zr) * zi + ci, k - 1)
  end

  def main(args) do
    n = case args do [a | _] -> String.to_integer(a); _ -> 200 end
    s = 2.0 / n
    pad = band(-n, 7)

    rows =
      for y <- 0..(n - 1) do
        ci = y * s - 1.0
        bits = for x <- 0..(n - 1), into: <<>>, do: (cr = x * s - 1.5; <<px(cr, ci, cr, ci, 50)::1>>)
        <<bits::bitstring, 0::size(pad)>>
      end

    IO.binwrite(["P4\n#{n} #{n}\n", rows])
  end
end
