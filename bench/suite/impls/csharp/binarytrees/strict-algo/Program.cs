using System;
using System.Diagnostics;
using System.Globalization;
using System.Text;

class Program
{
    sealed class Node
    {
        public readonly Node Left;
        public readonly Node Right;

        public Node(Node left, Node right)
        {
            Left = left;
            Right = right;
        }

        public long Check()
        {
            if (Left == null) return 1L;
            return 1L + Left.Check() + Right.Check();
        }
    }

    static Node Build(int depth)
    {
        if (depth > 0)
        {
            return new Node(Build(depth - 1), Build(depth - 1));
        }
        return new Node(null, null);
    }

    static string Solve(int n)
    {
        const int minDepth = 4;
        int maxDepth = Math.Max(minDepth + 2, n);
        int stretchDepth = maxDepth + 1;

        var sb = new StringBuilder(512);
        sb.Append("stretch tree of depth ").Append(stretchDepth)
          .Append("\t check: ").Append(Build(stretchDepth).Check()).Append('\n');

        Node longLivedTree = Build(maxDepth);

        for (int depth = minDepth; depth <= maxDepth; depth += 2)
        {
            long iterations = 1L << (maxDepth - depth + minDepth);
            long total = 0L;
            for (long i = 0; i < iterations; i++)
            {
                total += Build(depth).Check();
            }
            sb.Append(iterations).Append("\t trees of depth ").Append(depth)
              .Append("\t check: ").Append(total).Append('\n');
        }

        sb.Append("long lived tree of depth ").Append(maxDepth)
          .Append("\t check: ").Append(longLivedTree.Check()).Append('\n');
        return sb.ToString();
    }

    static void Main(string[] args)
    {
        int n = 10;
        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))
        {
            if (int.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out int v) && v >= 0)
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
