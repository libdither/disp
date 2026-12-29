using System;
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

    static void Main(string[] args)
    {
        byte[] comp = BuildCompTable();
        byte[] raw = ReadAllStdin();

        using var stdout = Console.OpenStandardOutput();
        using var output = new BufferedStream(stdout, 65536);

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
        output.Flush();
    }
}
