using System;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Text;

class Program
{
    static readonly byte[] BaseEnc = new byte[256];
    static readonly bool[] IsBase = new bool[256];

    static Program()
    {
        BaseEnc['a'] = 0; BaseEnc['A'] = 0; IsBase['a'] = true; IsBase['A'] = true;
        BaseEnc['c'] = 1; BaseEnc['C'] = 1; IsBase['c'] = true; IsBase['C'] = true;
        BaseEnc['g'] = 2; BaseEnc['G'] = 2; IsBase['g'] = true; IsBase['G'] = true;
        BaseEnc['t'] = 3; BaseEnc['T'] = 3; IsBase['t'] = true; IsBase['T'] = true;
    }

    sealed class KmerTable
    {
        ulong[] _keys; // stored as key + 1; 0 means empty slot
        uint[] _vals;
        int _mask;
        int _shift;
        int _size;
        int _limit;

        public KmerTable(int capPow2)
        {
            int cap = capPow2 < 64 ? 64 : capPow2;
            int bits = 0;
            while ((1 << bits) < cap) bits++;
            int sz = 1 << bits;
            _keys = new ulong[sz];
            _vals = new uint[sz];
            _mask = sz - 1;
            _shift = 64 - bits;
            _size = 0;
            _limit = (sz * 2) / 3;
        }

        void Grow()
        {
            ulong[] oldKeys = _keys;
            uint[] oldVals = _vals;
            int newSz = oldKeys.Length << 1;
            _keys = new ulong[newSz];
            _vals = new uint[newSz];
            _mask = newSz - 1;
            _shift--;
            _limit = (newSz * 2) / 3;
            for (int i = 0; i < oldKeys.Length; i++)
            {
                ulong k = oldKeys[i];
                if (k == 0UL) continue;
                int idx = (int)((k * 11400714819323198485UL) >> _shift) & _mask;
                while (_keys[idx] != 0UL) idx = (idx + 1) & _mask;
                _keys[idx] = k;
                _vals[idx] = oldVals[i];
            }
        }

        public void Inc(ulong key)
        {
            if (_size >= _limit) Grow();
            ulong k = key + 1UL;
            int idx = (int)((k * 11400714819323198485UL) >> _shift) & _mask;
            while (true)
            {
                ulong ek = _keys[idx];
                if (ek == k)
                {
                    _vals[idx]++;
                    return;
                }
                if (ek == 0UL)
                {
                    _keys[idx] = k;
                    _vals[idx] = 1U;
                    _size++;
                    return;
                }
                idx = (idx + 1) & _mask;
            }
        }

        public uint Get(ulong key)
        {
            ulong k = key + 1UL;
            int idx = (int)((k * 11400714819323198485UL) >> _shift) & _mask;
            while (true)
            {
                ulong ek = _keys[idx];
                if (ek == k) return _vals[idx];
                if (ek == 0UL) return 0U;
                idx = (idx + 1) & _mask;
            }
        }
    }

    readonly struct FreqEntry : IComparable<FreqEntry>
    {
        public readonly string Key;
        public readonly ulong Count;

        public FreqEntry(string key, ulong count)
        {
            Key = key;
            Count = count;
        }

        public int CompareTo(FreqEntry other)
        {
            int cmp = other.Count.CompareTo(Count);
            if (cmp != 0) return cmp;
            return string.CompareOrdinal(Key, other.Key);
        }
    }

    static byte[] ReadAllStdin()
    {
        using var stdin = Console.OpenStandardInput();
        using var ms = new MemoryStream();
        stdin.CopyTo(ms);
        return ms.ToArray();
    }

    static byte[] ReadSectionThree(byte[] raw)
    {
        int n = raw.Length;
        int pos = 0;
        bool inThree = false;
        byte[] seq = new byte[Math.Max(1024, n / 2)];
        int seqLen = 0;

        while (pos < n)
        {
            int lineStart = pos;
            while (pos < n && raw[pos] != (byte)'\n') pos++;
            int lineEnd = pos;
            if (pos < n) pos++;

            if (lineStart < lineEnd && raw[lineStart] == (byte)'>')
            {
                if (inThree) break;
                if (lineEnd - lineStart >= 6
                    && raw[lineStart + 1] == (byte)'T'
                    && raw[lineStart + 2] == (byte)'H'
                    && raw[lineStart + 3] == (byte)'R'
                    && raw[lineStart + 4] == (byte)'E'
                    && raw[lineStart + 5] == (byte)'E')
                {
                    inThree = true;
                }
            }
            else if (inThree)
            {
                for (int i = lineStart; i < lineEnd; i++)
                {
                    byte b = raw[i];
                    if (IsBase[b])
                    {
                        if (seqLen == seq.Length) Array.Resize(ref seq, seq.Length << 1);
                        seq[seqLen++] = BaseEnc[b];
                    }
                }
            }
        }
        Array.Resize(ref seq, seqLen);
        return seq;
    }

    static void AppendFreqs(StringBuilder sb, FreqEntry[] entries, int total)
    {
        Array.Sort(entries);
        ulong denom = total > 0 ? (ulong)total : 1UL;
        foreach (var e in entries)
        {
            ulong scaled = (200000UL * e.Count + denom) / (2UL * denom);
            sb.AppendFormat(CultureInfo.InvariantCulture, "{0} {1}.{2:D3}\n", e.Key, scaled / 1000UL, scaled % 1000UL);
        }
    }

    static uint CountPattern(byte[] seq, string pat)
    {
        int k = pat.Length;
        if (seq.Length < k) return 0U;

        int initCap = 64;
        if (k == 4) initCap = 512;
        else if (k == 6) initCap = 8192;
        else if (k >= 12)
        {
            int est = seq.Length > (1 << 20) ? (1 << 20) : seq.Length;
            initCap = 1024;
            while (initCap < est) initCap <<= 1;
        }

        var ht = new KmerTable(initCap);
        ulong mask = (1UL << (2 * k)) - 1UL;
        ulong key = 0UL;
        for (int i = 0; i < k - 1; i++)
        {
            key = (key << 2) | seq[i];
        }
        for (int i = k - 1; i < seq.Length; i++)
        {
            key = ((key << 2) | seq[i]) & mask;
            ht.Inc(key);
        }

        ulong target = 0UL;
        for (int i = 0; i < k; i++)
        {
            target = (target << 2) | BaseEnc[pat[i]];
        }
        return ht.Get(target);
    }

    static string Solve(byte[] raw)
    {
        byte[] seq = ReadSectionThree(raw);

        ulong[] c1 = new ulong[4];
        for (int i = 0; i < seq.Length; i++) c1[seq[i]]++;

        ulong[] c2 = new ulong[16];
        for (int i = 0; i + 1 < seq.Length; i++) c2[(seq[i] << 2) | seq[i + 1]]++;

        const string bases = "ACGT";
        FreqEntry[] e1 = new FreqEntry[4];
        for (int i = 0; i < 4; i++)
        {
            e1[i] = new FreqEntry(bases.Substring(i, 1), c1[i]);
        }
        FreqEntry[] e2 = new FreqEntry[16];
        for (int i = 0; i < 4; i++)
        {
            for (int j = 0; j < 4; j++)
            {
                e2[i * 4 + j] = new FreqEntry(string.Concat(bases[i], bases[j]), c2[i * 4 + j]);
            }
        }

        var sb = new StringBuilder(1024);
        AppendFreqs(sb, e1, seq.Length);
        sb.Append('\n');
        AppendFreqs(sb, e2, Math.Max(1, seq.Length - 1));
        sb.Append('\n');

        string[] patterns = {
            "GGT",
            "GGTA",
            "GGTATT",
            "GGTATTTTAATT",
            "GGTATTTTAATTTATAGT"
        };
        foreach (string pat in patterns)
        {
            sb.AppendFormat(CultureInfo.InvariantCulture, "{0}\t{1}\n", CountPattern(seq, pat), pat);
        }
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
