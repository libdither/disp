using System;
using System.Diagnostics;
using System.Globalization;
using System.IO;

class Program
{
    static byte[] BuildCompTable()
    {
        byte[] comp = new byte[256];
        for (int i = 0; i < 256; i++) comp[i] = (byte)i;
        const string src = "ABCDGHKMNRSTUVWY";
        const string dst = "TVGHCDMKNYSAABWR";
        for (int i = 0; i < src.Length; i++)
        {
            int c = src[i];
            byte d = (byte)dst[i];
            comp[c] = d;
            comp[c + 32] = d;
        }
        return comp;
    }

    static void FlushRevComp(Stream output, byte[] seq, int len, byte[] comp)
    {
        if (len == 0) return;
        for (int i = 0, j = len - 1; i <= j; i++, j--)
        {
            byte bi = seq[i];
            byte bj = seq[j];
            seq[i] = comp[bj];
            seq[j] = comp[bi];
        }
        for (int i = 0; i < len; i += 60)
        {
            int chunk = len - i < 60 ? len - i : 60;
            output.Write(seq, i, chunk);
            output.WriteByte((byte)'\n');
        }
    }

    static byte[] ReadAllStdin()
    {
        using var stdin = Console.OpenStandardInput();
        using var ms = new MemoryStream();
        stdin.CopyTo(ms);
        return ms.ToArray();
    }

    static byte[] Solve(byte[] raw, byte[] comp)
    {
        using var output = new MemoryStream(Math.Max(1024, raw.Length + 64));

        byte[] seq = new byte[Math.Max(1024, Math.Min(raw.Length, 1 << 20))];
        int seqLen = 0;

        int n = raw.Length;
        int pos = 0;
        while (pos < n)
        {
            int lineStart = pos;
            while (pos < n && raw[pos] != (byte)'\n') pos++;
            if (pos < n) pos++;
            int lineEnd = pos;

            if (lineStart < lineEnd && raw[lineStart] == (byte)'>')
            {
                FlushRevComp(output, seq, seqLen, comp);
                seqLen = 0;
                output.Write(raw, lineStart, lineEnd - lineStart);
            }
            else
            {
                for (int i = lineStart; i < lineEnd; i++)
                {
                    byte b = raw[i];
                    if (b != (byte)'\n' && b != (byte)'\r')
                    {
                        if (seqLen == seq.Length) Array.Resize(ref seq, seq.Length << 1);
                        seq[seqLen++] = b;
                    }
                }
            }
        }
        FlushRevComp(output, seq, seqLen, comp);
        return output.ToArray();
    }

    static void Main(string[] args)
    {
        byte[] comp = BuildCompTable();
        byte[] raw = ReadAllStdin();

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
                result = Solve(raw, comp);
                long dt = (long)((Stopwatch.GetTimestamp() - t0) * nsPerTick);
                Console.Error.Write("ITER_NS " + dt.ToString(CultureInfo.InvariantCulture) + "\n");
            }
        }
        else
        {
            result = Solve(raw, comp);
        }
        using var stdout = Console.OpenStandardOutput();
        stdout.Write(result, 0, result.Length);
        stdout.Flush();
    }
}
