using System;
using System.Diagnostics;
using System.Globalization;

class Program
{
    const int CacheCap = 256;
    const int KeySpace = 512;
    const ulong FnvPrime = 1099511628211UL;

    sealed class LruCache
    {
        readonly int[] _slotOfKey = new int[KeySpace];
        public readonly ulong[] Keys = new ulong[CacheCap];
        public readonly ulong[] Vals = new ulong[CacheCap];
        public readonly int[] Prev = new int[CacheCap];
        public readonly int[] Next = new int[CacheCap];
        public int Head = -1;
        public int Tail = -1;
        public int Size = 0;

        public LruCache()
        {
            Array.Fill(_slotOfKey, -1);
        }

        void MoveToFront(int idx)
        {
            if (idx == Head) return;
            int p = Prev[idx];
            int n = Next[idx];
            if (p != -1) Next[p] = n;
            if (n != -1) Prev[n] = p;
            else Tail = p;

            Prev[idx] = -1;
            Next[idx] = Head;
            if (Head != -1) Prev[Head] = idx;
            Head = idx;
            if (Tail == -1) Tail = idx;
        }

        public bool TryGet(int key, out ulong val)
        {
            int idx = _slotOfKey[key];
            if (idx == -1)
            {
                val = 0UL;
                return false;
            }
            MoveToFront(idx);
            val = Vals[idx];
            return true;
        }

        public bool Put(int key, ulong val)
        {
            int existing = _slotOfKey[key];
            if (existing != -1)
            {
                Vals[existing] = val;
                MoveToFront(existing);
                return false;
            }
            bool evicted = false;
            int idx;
            if (Size == CacheCap)
            {
                evicted = true;
                idx = Tail;
                _slotOfKey[Keys[idx]] = -1;
                int p = Prev[idx];
                Tail = p;
                if (p != -1) Next[p] = -1;
                else Head = -1;
            }
            else
            {
                idx = Size++;
            }
            Keys[idx] = (ulong)key;
            Vals[idx] = val;
            Prev[idx] = -1;
            Next[idx] = Head;
            if (Head != -1) Prev[Head] = idx;
            else Tail = idx;
            Head = idx;
            _slotOfKey[key] = idx;
            return evicted;
        }
    }

    static string Solve(ulong n)
    {
        var cache = new LruCache();
        ulong state = 0x123456789ABCDEF0UL;
        ulong checksum = 0xCBF29CE484222325UL;
        ulong hits = 0UL, misses = 0UL, evictions = 0UL;

        for (ulong step = 0UL; step < n; step++)
        {
            state = state * 6364136223846793005UL + 1442695040888963407UL;
            ulong op = (state >> 32) % 10UL;
            int key = (int)((state >> 16) & 511UL);
            if (op < 6UL)
            {
                if (cache.TryGet(key, out ulong val))
                {
                    hits++;
                    checksum = (checksum ^ val) * FnvPrime;
                }
                else
                {
                    misses++;
                    checksum = (checksum ^ ((ulong)key + 1UL)) * FnvPrime;
                }
            }
            else
            {
                ulong val = ((state >> 8) ^ step) & 0xFFFFFFFFUL;
                if (cache.Put(key, val)) evictions++;
            }
        }

        for (int cur = cache.Head; cur != -1; cur = cache.Next[cur])
        {
            checksum = (checksum ^ ((cache.Keys[cur] << 32) | cache.Vals[cur])) * FnvPrime;
        }

        return string.Format(
            CultureInfo.InvariantCulture,
            "{0} {1} {2} {3} {4}\n",
            hits, misses, evictions, cache.Size,
            checksum.ToString("x16", CultureInfo.InvariantCulture)
        );
    }

    static void Main(string[] args)
    {
        ulong n = 2000UL;
        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))
        {
            if (ulong.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out ulong v))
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
