using System;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Text;

class Program
{
    static readonly string[] VariantNames = {
        "agggtaaa|tttaccct",
        "[cgt]gggtaaa|tttaccc[acg]",
        "a[act]ggtaaa|tttacc[agt]t",
        "ag[act]gtaaa|tttac[agt]ct",
        "agg[act]taaa|ttta[agt]cct",
        "aggg[acg]aaa|ttt[cgt]ccct",
        "agggt[cgt]aa|tt[acg]accct",
        "agggta[cgt]a|t[acg]taccct",
        "agggtaa[cgt]|[acg]ttaccct"
    };

    sealed class ByteBuf
    {
        public byte[] Data;
        public int Len;

        public ByteBuf(int cap)
        {
            Data = new byte[cap < 16 ? 16 : cap];
            Len = 0;
        }

        public void Reset() => Len = 0;

        void Ensure(int extra)
        {
            if (Len + extra > Data.Length)
            {
                int next = Data.Length << 1;
                if (next < Len + extra) next = Len + extra;
                Array.Resize(ref Data, next);
            }
        }

        public void Add(byte b)
        {
            if (Len == Data.Length) Array.Resize(ref Data, Data.Length << 1);
            Data[Len++] = b;
        }

        public void Add3(byte b0, byte b1, byte b2)
        {
            Ensure(3);
            Data[Len++] = b0;
            Data[Len++] = b1;
            Data[Len++] = b2;
        }

        public void AddRange(byte[] src, int off, int count)
        {
            if (count <= 0) return;
            Ensure(count);
            Buffer.BlockCopy(src, off, Data, Len, count);
            Len += count;
        }
    }

    static byte[] ReadAllStdin()
    {
        using var stdin = Console.OpenStandardInput();
        using var ms = new MemoryStream();
        stdin.CopyTo(ms);
        return ms.ToArray();
    }

    static int Encode8(int[] b)
    {
        return (b[0] << 14) | (b[1] << 12) | (b[2] << 10) | (b[3] << 8)
             | (b[4] << 6) | (b[5] << 4) | (b[6] << 2) | b[7];
    }

    static sbyte[] BuildVariantLUT()
    {
        sbyte[] lut = new sbyte[65536];
        Array.Fill(lut, (sbyte)-1);
        int[] fwd = { 0, 2, 2, 2, 3, 0, 0, 0 }; // agggtaaa
        int[] rev = { 3, 3, 3, 0, 1, 1, 1, 3 }; // tttaccct

        lut[Encode8(fwd)] = 0;
        lut[Encode8(rev)] = 0;

        for (int pos = 0; pos < 8; pos++)
        {
            for (int alt = 0; alt < 4; alt++)
            {
                if (alt != fwd[pos])
                {
                    int[] m = (int[])fwd.Clone();
                    m[pos] = alt;
                    lut[Encode8(m)] = (sbyte)(pos + 1);
                }
                if (alt != rev[pos])
                {
                    int[] m = (int[])rev.Clone();
                    m[pos] = alt;
                    lut[Encode8(m)] = (sbyte)(8 - pos);
                }
            }
        }
        return lut;
    }

    static int IndexByte(byte[] arr, int from, int end, byte target)
    {
        int rel = Array.IndexOf(arr, target, from, end - from);
        return rel;
    }

    static ByteBuf StripHeadersAndNewlines(byte[] raw)
    {
        var dst = new ByteBuf(raw.Length);
        int n = raw.Length;
        int i = 0;
        while (i < n)
        {
            if (raw[i] == (byte)'>')
            {
                int nl = IndexByte(raw, i, n, (byte)'\n');
                if (nl >= 0)
                {
                    i = nl + 1;
                    continue;
                }
            }
            if (raw[i] == (byte)'\n')
            {
                i++;
                continue;
            }
            dst.Add(raw[i++]);
        }
        return dst;
    }

    static int[] CountVariants(byte[] seq, int len)
    {
        byte[] baseCode = new byte[256];
        Array.Fill(baseCode, (byte)4);
        baseCode['a'] = 0; baseCode['A'] = 0;
        baseCode['c'] = 1; baseCode['C'] = 1;
        baseCode['g'] = 2; baseCode['G'] = 2;
        baseCode['t'] = 3; baseCode['T'] = 3;

        sbyte[] lut = BuildVariantLUT();
        int[] counts = new int[9];
        int[] lastEnd = new int[9];
        int win = 0;
        int valid = 0;

        for (int i = 0; i < len; i++)
        {
            int c = baseCode[seq[i]];
            if (c < 4)
            {
                win = ((win << 2) | c) & 0xFFFF;
                valid++;
                if (valid >= 8)
                {
                    int p = lut[win];
                    if (p >= 0)
                    {
                        int start = i - 7;
                        if (start >= lastEnd[p])
                        {
                            counts[p]++;
                            lastEnd[p] = i + 1;
                        }
                    }
                }
            }
            else
            {
                valid = 0;
            }
        }
        return counts;
    }

    static void SubPass1(ByteBuf src, ByteBuf dst)
    {
        dst.Reset();
        byte[] s = src.Data;
        int n = src.Len;
        int i = 0;
        while (i < n)
        {
            if (i + 3 < n && s[i] == (byte)'t' && s[i + 1] == (byte)'H' && s[i + 2] == (byte)'a'
                && (s[i + 3] == (byte)'N' || s[i + 3] == (byte)'t'))
            {
                dst.Add3((byte)'<', (byte)'4', (byte)'>');
                i += 4;
            }
            else
            {
                dst.Add(s[i++]);
            }
        }
    }

    static void SubPass2(ByteBuf src, ByteBuf dst)
    {
        dst.Reset();
        byte[] s = src.Data;
        int n = src.Len;
        int i = 0;
        while (i < n)
        {
            if (i + 2 < n)
            {
                byte b0 = s[i], b1 = s[i + 1], b2 = s[i + 2];
                if ((b0 == (byte)'a' && b1 == (byte)'N' && b2 == (byte)'D')
                    || (b0 == (byte)'c' && b1 == (byte)'a' && b2 == (byte)'N')
                    || (b0 == (byte)'H' && b1 == (byte)'a' && (b2 == (byte)'D' || b2 == (byte)'S'))
                    || (b0 == (byte)'W' && b1 == (byte)'a' && b2 == (byte)'S'))
                {
                    dst.Add3((byte)'<', (byte)'3', (byte)'>');
                    i += 3;
                    continue;
                }
            }
            dst.Add(s[i++]);
        }
    }

    static void SubPass3(ByteBuf src, ByteBuf dst)
    {
        dst.Reset();
        byte[] s = src.Data;
        int n = src.Len;
        int i = 0;
        while (i < n)
        {
            if (i + 1 < n)
            {
                byte b0 = s[i], b1 = s[i + 1];
                if ((b0 == (byte)'a' && (b1 == (byte)'N' || b1 == (byte)'S' || b1 == (byte)'t'))
                    || (b0 == (byte)'B' && b1 == (byte)'Y'))
                {
                    dst.Add3((byte)'<', (byte)'2', (byte)'>');
                    i += 2;
                    continue;
                }
            }
            dst.Add(s[i++]);
        }
    }

    static void SubPass4(ByteBuf src, ByteBuf dst)
    {
        dst.Reset();
        byte[] s = src.Data;
        int n = src.Len;
        int i = 0;
        while (i < n)
        {
            int lt = IndexByte(s, i, n, (byte)'<');
            if (lt < 0)
            {
                dst.AddRange(s, i, n - i);
                break;
            }
            dst.AddRange(s, i, lt - i);
            int gt = IndexByte(s, lt + 1, n, (byte)'>');
            if (gt < 0)
            {
                dst.AddRange(s, lt, n - lt);
                break;
            }
            dst.Add((byte)'|');
            i = gt + 1;
        }
    }

    static void SubPass5(ByteBuf src, ByteBuf dst)
    {
        dst.Reset();
        byte[] s = src.Data;
        int n = src.Len;
        int i = 0;
        while (i < n)
        {
            int bar = IndexByte(s, i, n, (byte)'|');
            if (bar < 0)
            {
                dst.AddRange(s, i, n - i);
                break;
            }
            dst.AddRange(s, i, bar - i);
            i = bar;
            if (i + 2 < n && s[i + 1] != (byte)'|')
            {
                int end = IndexByte(s, i + 2, n, (byte)'|');
                if (end >= 0)
                {
                    dst.Add((byte)'-');
                    i = end + 1;
                    continue;
                }
                dst.AddRange(s, i, n - i);
                break;
            }
            dst.Add((byte)'|');
            i++;
        }
    }

    static string Solve(byte[] raw)
    {
        int ilen = raw.Length;
        ByteBuf stripped = StripHeadersAndNewlines(raw);
        int clen = stripped.Len;

        int[] counts = CountVariants(stripped.Data, stripped.Len);

        int cap = clen + (clen >> 3) + 16;
        var bufA = new ByteBuf(cap);
        var bufB = new ByteBuf(cap);

        SubPass1(stripped, bufA);
        SubPass2(bufA, bufB);
        SubPass3(bufB, bufA);
        SubPass4(bufA, bufB);
        SubPass5(bufB, bufA);
        int flen = bufA.Len;

        var sb = new StringBuilder(512);
        for (int i = 0; i < VariantNames.Length; i++)
        {
            sb.AppendFormat(CultureInfo.InvariantCulture, "{0} {1}\n", VariantNames[i], counts[i]);
        }
        sb.AppendFormat(CultureInfo.InvariantCulture, "\n{0}\n{1}\n{2}\n", ilen, clen, flen);
        return sb.ToString();
    }

    static void Main(string[] args)
    {
        byte[] raw = ReadAllStdin();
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
                result = Solve(raw);
                long dt = (long)((Stopwatch.GetTimestamp() - t0) * nsPerTick);
                Console.Error.Write("ITER_NS " + dt.ToString(CultureInfo.InvariantCulture) + "\n");
            }
            Console.Write(result);
        }
        else
        {
            Console.Write(Solve(raw));
        }
    }
}
