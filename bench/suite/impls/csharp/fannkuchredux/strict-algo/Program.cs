using System;
using System.Diagnostics;
using System.Globalization;

class Program
{
    static string Solve(int n)
    {
        int[] perm = new int[n];
        int[] perm1 = new int[n];
        int[] count = new int[n];
        for (int i = 0; i < n; i++)
        {
            perm1[i] = i;
        }

        int maxFlips = 0;
        int checksum = 0;
        int permCount = 0;
        int r = n;

        while (true)
        {
            while (r != 1)
            {
                count[r - 1] = r;
                r--;
            }

            Array.Copy(perm1, perm, n);
            int flips = 0;
            while (true)
            {
                int k = perm[0];
                if (k == 0) break;
                int k2 = (k + 1) >> 1;
                for (int i = 0; i < k2; i++)
                {
                    int tmp = perm[i];
                    perm[i] = perm[k - i];
                    perm[k - i] = tmp;
                }
                flips++;
            }

            if (flips > maxFlips) maxFlips = flips;
            if ((permCount & 1) == 0)
                checksum += flips;
            else
                checksum -= flips;

            while (true)
            {
                if (r == n)
                {
                    return string.Format(CultureInfo.InvariantCulture, "{0}\nPfannkuchen({1}) = {2}\n", checksum, n, maxFlips);
                }
                int perm0 = perm1[0];
                for (int i = 0; i < r; i++)
                {
                    perm1[i] = perm1[i + 1];
                }
                perm1[r] = perm0;
                count[r]--;
                if (count[r] > 0) break;
                r++;
            }
            permCount++;
        }
    }

    static void Main(string[] args)
    {
        int n = 7;
        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))
        {
            if (int.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out int v) && v >= 1)
                n = v;
        }

        int iters = 0;
        string rawIters = Environment.GetEnvironmentVariable("BENCH_ITERS");
        if (!string.IsNullOrEmpty(rawIters) && int.TryParse(rawIters.Trim(), NumberStyles.Integer, CultureInfo.InvariantCulture, out int parsed) && parsed > 0)
            iters = parsed;
        if (iters > 0)
        {
            double nsPerTick = 1e9 / Stopwatch.Frequency;
            string result = "";
            for (int iter = 0; iter < iters; iter++)
            {
                long t0 = Stopwatch.GetTimestamp();
                result = Solve(n);
                long dt = (long)((Stopwatch.GetTimestamp() - t0) * nsPerTick);
                Console.Error.Write("ITER_NS " + dt.ToString(CultureInfo.InvariantCulture) + "\n");
            }
            Console.Write(result);
        }
        else
        {
            Console.Write(Solve(n));
        }
    }
}
