using System;
using System.Diagnostics;
using System.Globalization;

class Program
{
    sealed class Node
    {
        public readonly ulong Hash;
        public readonly Node Left;
        public readonly Node Right;

        public Node(ulong hash, Node left, Node right)
        {
            Hash = hash;
            Left = left;
            Right = right;
        }
    }

    static ulong Mix64(ulong x)
    {
        x = (x ^ (x >> 30)) * 0xBF58476D1CE4E5B9UL;
        x = (x ^ (x >> 27)) * 0x94D049BB133111EBUL;
        return x ^ (x >> 31);
    }

    static ulong NodeHash(ulong lh, ulong rh)
    {
        ulong rot = (rh << 17) | (rh >> 47);
        return Mix64(lh ^ rot ^ 0xD1B54A32D192ED03UL);
    }

    static Node Build(int depth, ulong idx)
    {
        if (depth == 0)
        {
            return new Node(Mix64(idx ^ 0x9E3779B97F4A7C15UL), null, null);
        }
        Node left = Build(depth - 1, idx << 1);
        Node right = Build(depth - 1, (idx << 1) | 1UL);
        return new Node(NodeHash(left.Hash, right.Hash), left, right);
    }

    static ulong Verify(Node node)
    {
        if (node.Left == null) return 1UL;
        if (node.Hash != NodeHash(node.Left.Hash, node.Right.Hash)) return 0UL;
        ulong lc = Verify(node.Left);
        if (lc == 0UL) return 0UL;
        ulong rc = Verify(node.Right);
        if (rc == 0UL) return 0UL;
        return 1UL + lc + rc;
    }

    static string Solve(int depth)
    {
        Node root = Build(depth, 0UL);
        ulong verified = Verify(root);
        return string.Format(CultureInfo.InvariantCulture, "{0} {1}\n", root.Hash.ToString("x16", CultureInfo.InvariantCulture), verified);
    }

    static void Main(string[] args)
    {
        int depth = 10;
        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))
        {
            if (int.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out int v) && v >= 0)
                depth = v;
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
                result = Solve(depth);
                long dt = (long)((Stopwatch.GetTimestamp() - t0) * nsPerTick);
                Console.Error.Write("ITER_NS " + dt.ToString(CultureInfo.InvariantCulture) + "\n");
            }
            Console.Write(result);
        }
        else
        {
            Console.Write(Solve(depth));
        }
    }
}
