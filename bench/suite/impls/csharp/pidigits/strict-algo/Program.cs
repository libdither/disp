using System;
using System.Globalization;
using System.IO;
using System.Numerics;
using System.Text;

class Program
{
    static void Main(string[] args)
    {
        int n = 30;
        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))
        {
            if (int.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out int v) && v >= 0)
                n = v;
        }

        BigInteger acc = BigInteger.Zero;
        BigInteger den = BigInteger.One;
        BigInteger num = BigInteger.One;
        BigInteger big3 = new BigInteger(3);
        BigInteger big10 = new BigInteger(10);

        using var stdout = Console.OpenStandardOutput();
        using var output = new BufferedStream(stdout, 16384);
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
        output.Flush();
    }
}
