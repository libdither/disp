using System;
using System.Globalization;
using System.IO;
using System.Text;

class Program
{
    const int LineWidth = 60;
    const int IM = 139968;
    const int IA = 3877;
    const int IC = 29573;

    static readonly byte[] Alu = Encoding.ASCII.GetBytes(
        "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
        "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
        "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
        "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
    );

    static int _seed = 42;

    static void MakeCumulative(double[] probs)
    {
        double cp = 0.0;
        for (int i = 0; i < probs.Length; i++)
        {
            cp += probs[i];
            probs[i] = cp;
        }
        probs[probs.Length - 1] = 1.0;
    }

    static void RepeatFasta(Stream output, string header, byte[] seq, int count)
    {
        byte[] hdr = Encoding.ASCII.GetBytes(header);
        output.Write(hdr, 0, hdr.Length);
        if (count <= 0) return;

        int seqLen = seq.Length;
        byte[] ext = new byte[seqLen + LineWidth];
        Buffer.BlockCopy(seq, 0, ext, 0, seqLen);
        Buffer.BlockCopy(seq, 0, ext, seqLen, LineWidth);

        int pos = 0;
        int rem = count;
        while (rem > 0)
        {
            int chunk = rem < LineWidth ? rem : LineWidth;
            output.Write(ext, pos, chunk);
            output.WriteByte((byte)'\n');
            pos += chunk;
            if (pos >= seqLen) pos -= seqLen;
            rem -= chunk;
        }
    }

    static void RandomFasta(Stream output, string header, byte[] chars, double[] probs, int count)
    {
        byte[] hdr = Encoding.ASCII.GetBytes(header);
        output.Write(hdr, 0, hdr.Length);
        if (count <= 0) return;

        byte[] line = new byte[LineWidth + 1];
        int s = _seed;
        int rem = count;
        while (rem > 0)
        {
            int chunk = rem < LineWidth ? rem : LineWidth;
            for (int i = 0; i < chunk; i++)
            {
                s = (s * IA + IC) % IM;
                double r = (double)s / (double)IM;
                int j = 0;
                while (probs[j] < r) j++;
                line[i] = chars[j];
            }
            line[chunk] = (byte)'\n';
            output.Write(line, 0, chunk + 1);
            rem -= chunk;
        }
        _seed = s;
    }

    static void Main(string[] args)
    {
        int n = 1000;
        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))
        {
            if (int.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out int v) && v >= 0)
                n = v;
        }

        byte[] iubChars = { (byte)'a', (byte)'c', (byte)'g', (byte)'t', (byte)'B', (byte)'D', (byte)'H', (byte)'K', (byte)'M', (byte)'N', (byte)'R', (byte)'S', (byte)'V', (byte)'W', (byte)'Y' };
        double[] iubProbs = {
            0.27, 0.12, 0.12, 0.27,
            0.02, 0.02, 0.02, 0.02,
            0.02, 0.02, 0.02, 0.02,
            0.02, 0.02, 0.02
        };
        byte[] hsChars = { (byte)'a', (byte)'c', (byte)'g', (byte)'t' };
        double[] hsProbs = {
            0.3029549426680,
            0.1979883004921,
            0.1975473066391,
            0.3015094502008
        };
        MakeCumulative(iubProbs);
        MakeCumulative(hsProbs);

        using var stdout = Console.OpenStandardOutput();
        using var output = new BufferedStream(stdout, 65536);
        RepeatFasta(output, ">ONE Homo sapiens alu\n", Alu, 2 * n);
        RandomFasta(output, ">TWO IUB ambiguity codes\n", iubChars, iubProbs, 3 * n);
        RandomFasta(output, ">THREE Homo sapiens frequency\n", hsChars, hsProbs, 5 * n);
        output.Flush();
    }
}
