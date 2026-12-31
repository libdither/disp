using System;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Text;

class Program
{
    sealed class Stage
    {
        public readonly uint Prime;
        public Stage Next;

        public Stage(uint prime)
        {
            Prime = prime;
        }
    }

    static byte[] Solve(int n)
    {
        if (n <= 0) return Array.Empty<byte>();

        Stage head = null;
        Stage tail = null;
        int found = 0;
        uint cand = 2;

        var sb = new StringBuilder(n * 6);
        while (found < n)
        {
            bool passed = true;
            for (Stage s = head; s != null; s = s.Next)
            {
                if (cand % s.Prime == 0U)
                {
                    passed = false;
                    break;
                }
            }
            if (passed)
            {
                sb.Append(cand.ToString(CultureInfo.InvariantCulture)).Append('\n');
                var node = new Stage(cand);
                if (tail != null) tail.Next = node;
                else head = node;
                tail = node;
                found++;
            }
            cand++;
        }

        return Encoding.ASCII.GetBytes(sb.ToString());
    }

    static void Main(string[] args)
    {
        int n = 100;
        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))
        {
            if (int.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out int v) && v >= 0)
                n = v;
        }

        int iters = 0;
        string rawIters = Environment.GetEnvironmentVariable("BENCH_ITERS");
        if (!string.IsNullOrEmpty(rawIters) && int.TryParse(rawIters.Trim(), NumberStyles.Integer, CultureInfo.InvariantCulture, out int parsed) && parsed > 0)
            iters = parsed;
        byte[] bytes;
        if (iters > 0)
        {
            double nsPerTick = 1e9 / Stopwatch.Frequency;
            bytes = Array.Empty<byte>();
            for (int iter = 0; iter < iters; iter++)
            {
                long t0 = Stopwatch.GetTimestamp();
                bytes = Solve(n);
                long dt = (long)((Stopwatch.GetTimestamp() - t0) * nsPerTick);
                Console.Error.Write("ITER_NS " + dt.ToString(CultureInfo.InvariantCulture) + "\n");
            }
        }
        else
        {
            bytes = Solve(n);
        }
        if (bytes.Length > 0)
        {
            using var stdout = Console.OpenStandardOutput();
            stdout.Write(bytes, 0, bytes.Length);
            stdout.Flush();
        }
    }
}
