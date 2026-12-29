using System;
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

    static void Main(string[] args)
    {
        int n = 100;
        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))
        {
            if (int.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out int v) && v >= 0)
                n = v;
        }
        if (n <= 0) return;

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

        byte[] bytes = Encoding.ASCII.GetBytes(sb.ToString());
        using var stdout = Console.OpenStandardOutput();
        stdout.Write(bytes, 0, bytes.Length);
        stdout.Flush();
    }
}
