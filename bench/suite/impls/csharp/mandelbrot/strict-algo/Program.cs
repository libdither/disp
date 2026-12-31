using System;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Text;

class Program
{
    static byte[] Solve(int n)
    {
        int rowBytes = (n + 7) / 8;
        double invN = 2.0 / (double)n;
        byte[] rowBuf = new byte[rowBytes];

        using var output = new MemoryStream(n * rowBytes + 32);

        byte[] header = Encoding.ASCII.GetBytes(string.Format(CultureInfo.InvariantCulture, "P4\n{0} {0}\n", n));
        output.Write(header, 0, header.Length);

        for (int y = 0; y < n; y++)
        {
            double ci = (double)y * invN - 1.0;
            int byteAcc = 0;
            int bitNum = 0;
            int rowIdx = 0;

            for (int x = 0; x < n; x++)
            {
                double cr = (double)x * invN - 1.5;
                double zr = 0.0;
                double zi = 0.0;
                double tr = 0.0;
                double ti = 0.0;

                for (int i = 0; i < 50 && tr + ti <= 4.0; i++)
                {
                    zi = (zr + zr) * zi + ci;
                    zr = tr - ti + cr;
                    tr = zr * zr;
                    ti = zi * zi;
                }

                byteAcc <<= 1;
                if (tr + ti <= 4.0) byteAcc |= 1;
                bitNum++;
                if (bitNum == 8)
                {
                    rowBuf[rowIdx++] = (byte)byteAcc;
                    byteAcc = 0;
                    bitNum = 0;
                }
            }

            if (bitNum != 0)
            {
                rowBuf[rowIdx] = (byte)(byteAcc << (8 - bitNum));
            }
            output.Write(rowBuf, 0, rowBytes);
        }
        return output.ToArray();
    }

    static void Main(string[] args)
    {
        int n = 200;
        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))
        {
            if (int.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out int v) && v >= 1)
                n = v;
        }

        int iters = 0;
        string rawIters = Environment.GetEnvironmentVariable("BENCH_ITERS");
        if (!string.IsNullOrEmpty(rawIters) && int.TryParse(rawIters.Trim(), NumberStyles.Integer, CultureInfo.InvariantCulture, out int parsed) && parsed > 0)
            iters = parsed;
        byte[] result;
        if (iters > 0)
        {
            double nsPerTick = 1e9 / Stopwatch.Frequency;
            result = Array.Empty<byte>();
            for (int iter = 0; iter < iters; iter++)
            {
                long t0 = Stopwatch.GetTimestamp();
                result = Solve(n);
                long dt = (long)((Stopwatch.GetTimestamp() - t0) * nsPerTick);
                Console.Error.Write("ITER_NS " + dt.ToString(CultureInfo.InvariantCulture) + "\n");
            }
        }
        else
        {
            result = Solve(n);
        }
        using var stdout = Console.OpenStandardOutput();
        stdout.Write(result, 0, result.Length);
        stdout.Flush();
    }
}
