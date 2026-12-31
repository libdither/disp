using System;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Numerics;
using System.Text;

class Program
{
    static byte[] Solve(int n)
    {
        BigInteger acc = BigInteger.Zero;
        BigInteger den = BigInteger.One;
        BigInteger num = BigInteger.One;
        BigInteger big3 = new BigInteger(3);
        BigInteger big10 = new BigInteger(10);

        using var output = new MemoryStream(Math.Max(256, n * 2));
        byte[] line = new byte[10];
        long k = 0;
        int col = 0;
        int i = 0;

        while (i < n)
        {
            k++;
            long k2 = 2L * k + 1L;

            acc += num << 1;
            acc *= k2;
            den *= k2;
            num *= k;

            if (acc < num) continue;

            BigInteger d3 = BigInteger.DivRem(num * big3 + acc, den, out BigInteger rem);
            if (rem + num >= den) continue;

            line[col++] = (byte)('0' + (int)d3);
            i++;

            if (col == 10)
            {
                output.Write(line, 0, 10);
                byte[] tail = Encoding.ASCII.GetBytes(string.Format(CultureInfo.InvariantCulture, "\t:{0}\n", i));
                output.Write(tail, 0, tail.Length);
                col = 0;
            }

            acc -= den * d3;
            acc *= big10;
            num *= big10;
        }

        if (col > 0)
        {
            while (col < 10) line[col++] = (byte)' ';
            output.Write(line, 0, 10);
            byte[] tail = Encoding.ASCII.GetBytes(string.Format(CultureInfo.InvariantCulture, "\t:{0}\n", n));
            output.Write(tail, 0, tail.Length);
        }
        return output.ToArray();
    }

    static void Main(string[] args)
    {
        int n = 30;
        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))
        {
            if (int.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out int v) && v >= 0)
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
