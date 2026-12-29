using System;
using System.Diagnostics;
using System.Globalization;

class Program
{
    static double EvalA(int i, int j)
    {
        long s = (long)i + (long)j;
        return 1.0 / (double)((s * (s + 1L)) / 2L + (long)i + 1L);
    }

    static void MulAv(int n, double[] v, double[] av)
    {
        for (int i = 0; i < n; i++)
        {
            double sum = 0.0;
            for (int j = 0; j < n; j++)
            {
                sum += EvalA(i, j) * v[j];
            }
            av[i] = sum;
        }
    }

    static void MulAtv(int n, double[] v, double[] atv)
    {
        for (int i = 0; i < n; i++)
        {
            double sum = 0.0;
            for (int j = 0; j < n; j++)
            {
                sum += EvalA(j, i) * v[j];
            }
            atv[i] = sum;
        }
    }

    static void MulAtAv(int n, double[] v, double[] atav, double[] tmp)
    {
        MulAv(n, v, tmp);
        MulAtv(n, tmp, atav);
    }

    static string Solve(int n)
    {
        double[] u = new double[n];
        double[] vArr = new double[n];
        double[] tmp = new double[n];
        for (int i = 0; i < n; i++) u[i] = 1.0;

        for (int i = 0; i < 10; i++)
        {
            MulAtAv(n, u, vArr, tmp);
            MulAtAv(n, vArr, u, tmp);
        }

        double vBv = 0.0;
        double vv = 0.0;
        for (int i = 0; i < n; i++)
        {
            vBv += u[i] * vArr[i];
            vv += vArr[i] * vArr[i];
        }

        return Math.Sqrt(vBv / vv).ToString("F9", CultureInfo.InvariantCulture) + "\n";
    }

    static void Main(string[] args)
    {
        int n = 100;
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
