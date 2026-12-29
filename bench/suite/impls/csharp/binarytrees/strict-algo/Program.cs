using System;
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

        public int Check()
        {
            if (Left == null) return 1;
            return 1 + Left.Check() + Right.Check();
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

    static void Main(string[] args)
    {
        int n = 10;
        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))
        {
            if (int.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out int v) && v >= 0)
                n = v;
        }

        const int minDepth = 4;
        int maxDepth = Math.Max(minDepth + 2, n);
        int stretchDepth = maxDepth + 1;

        var sb = new StringBuilder(512);
        sb.Append("stretch tree of depth ").Append(stretchDepth)
          .Append("\t check: ").Append(Build(stretchDepth).Check()).Append('\n');

        Node longLivedTree = Build(maxDepth);

        for (int depth = minDepth; depth <= maxDepth; depth += 2)
        {
            int iterations = 1 << (maxDepth - depth + minDepth);
            int total = 0;
            for (int i = 0; i < iterations; i++)
            {
                total += Build(depth).Check();
            }
            sb.Append(iterations).Append("\t trees of depth ").Append(depth)
              .Append("\t check: ").Append(total).Append('\n');
        }

        sb.Append("long lived tree of depth ").Append(maxDepth)
          .Append("\t check: ").Append(longLivedTree.Check()).Append('\n');
        Console.Write(sb.ToString());
    }
}
