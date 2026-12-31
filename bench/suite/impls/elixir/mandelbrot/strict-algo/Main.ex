defmodule Main do
  import Bitwise

  defp pixel(cr, ci, zr, zi, left) do
    rr = zr * zr
    ii = zi * zi

    cond do
      rr + ii > 4.0 -> 0
      left == 1 -> 1
      true -> pixel(cr, ci, rr - ii + cr, (zr + zr) * zi + ci, left - 1)
    end
  end

  def main(args) do
    n = Benchmark.number(args, 200)

    Benchmark.run(fn ->
      scale = 2.0 / n

      rows =
        for y <- 0..(n - 1) do
          ci = y * scale - 1.0

          bits =
            for x <- 0..(n - 1), into: <<>> do
              cr = x * scale - 1.5
              <<pixel(cr, ci, cr, ci, 50)::1>>
            end

          <<bits::bitstring, 0::size(band(-n, 7))>>
        end

      ["P4\n#{n} #{n}\n", rows]
    end)
  end
end
