using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.Text;

class Program
{
    const int JNull = 0;
    const int JBool = 1;
    const int JInt = 2;
    const int JStr = 3;
    const int JArr = 4;
    const int JObj = 5;

    readonly struct JKV
    {
        public readonly string Key;
        public readonly JVal Val;
        public JKV(string key, JVal val) { Key = key; Val = val; }
    }

    sealed class JVal
    {
        public readonly int Kind;
        public readonly bool BVal;
        public readonly long IVal;
        public readonly string SVal;
        public readonly List<JVal> ArrVal;
        public readonly List<JKV> ObjVal;

        JVal(int kind, bool bVal, long iVal, string sVal, List<JVal> arrVal, List<JKV> objVal)
        {
            Kind = kind;
            BVal = bVal;
            IVal = iVal;
            SVal = sVal;
            ArrVal = arrVal;
            ObjVal = objVal;
        }

        public static readonly JVal NullVal = new JVal(JNull, false, 0, null, null, null);
        public static readonly JVal TrueVal = new JVal(JBool, true, 0, null, null, null);
        public static readonly JVal FalseVal = new JVal(JBool, false, 0, null, null, null);

        public static JVal OfInt(long v) => new JVal(JInt, false, v, null, null, null);
        public static JVal OfStr(string s) => new JVal(JStr, false, 0, s, null, null);
        public static JVal OfArr(List<JVal> a) => new JVal(JArr, false, 0, null, a, null);
        public static JVal OfObj(List<JKV> o) => new JVal(JObj, false, 0, null, null, o);
    }

    sealed class ByteBuf
    {
        public byte[] Data;
        public int Len;

        public ByteBuf(int cap)
        {
            Data = new byte[cap < 32 ? 32 : cap];
            Len = 0;
        }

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

        public void AddAscii(string s)
        {
            int n = s.Length;
            Ensure(n);
            for (int i = 0; i < n; i++) Data[Len++] = (byte)s[i];
        }

        public void AddInt(long v)
        {
            AddAscii(v.ToString(CultureInfo.InvariantCulture));
        }

        public bool EqualsBytes(byte[] other, int otherLen)
        {
            if (Len != otherLen) return false;
            for (int i = 0; i < Len; i++)
            {
                if (Data[i] != other[i]) return false;
            }
            return true;
        }
    }

    sealed class Parser
    {
        readonly byte[] _src;
        readonly int _len;
        public int Pos;

        public Parser(byte[] src, int len)
        {
            _src = src;
            _len = len;
            Pos = 0;
        }

        public void SkipWS()
        {
            while (Pos < _len)
            {
                byte c = _src[Pos];
                if (c == (byte)' ' || c == (byte)'\t' || c == (byte)'\n' || c == (byte)'\r')
                    Pos++;
                else
                    break;
            }
        }

        public JVal ParseValue()
        {
            SkipWS();
            if (Pos >= _len) return null;
            byte c = _src[Pos];
            if (c == (byte)'n')
            {
                if (Pos + 4 <= _len && _src[Pos + 1] == (byte)'u' && _src[Pos + 2] == (byte)'l' && _src[Pos + 3] == (byte)'l')
                {
                    Pos += 4;
                    return JVal.NullVal;
                }
                return null;
            }
            if (c == (byte)'t')
            {
                if (Pos + 4 <= _len && _src[Pos + 1] == (byte)'r' && _src[Pos + 2] == (byte)'u' && _src[Pos + 3] == (byte)'e')
                {
                    Pos += 4;
                    return JVal.TrueVal;
                }
                return null;
            }
            if (c == (byte)'f')
            {
                if (Pos + 5 <= _len && _src[Pos + 1] == (byte)'a' && _src[Pos + 2] == (byte)'l' && _src[Pos + 3] == (byte)'s' && _src[Pos + 4] == (byte)'e')
                {
                    Pos += 5;
                    return JVal.FalseVal;
                }
                return null;
            }
            if (c == (byte)'"')
            {
                string s = ParseString();
                return s != null ? JVal.OfStr(s) : null;
            }
            if (c == (byte)'[') return ParseArray();
            if (c == (byte)'{') return ParseObject();
            if (c == (byte)'-' || (c >= (byte)'0' && c <= (byte)'9')) return ParseInt();
            return null;
        }

        JVal ParseInt()
        {
            bool neg = false;
            if (_src[Pos] == (byte)'-')
            {
                neg = true;
                Pos++;
            }
            if (Pos >= _len || _src[Pos] < (byte)'0' || _src[Pos] > (byte)'9') return null;
            long val = 0;
            while (Pos < _len && _src[Pos] >= (byte)'0' && _src[Pos] <= (byte)'9')
            {
                val = val * 10L + (_src[Pos] - (byte)'0');
                Pos++;
            }
            return JVal.OfInt(neg ? -val : val);
        }

        string ParseString()
        {
            if (Pos >= _len || _src[Pos] != (byte)'"') return null;
            Pos++;
            int start = Pos;
            while (Pos < _len && _src[Pos] != (byte)'"' && _src[Pos] != (byte)'\\') Pos++;
            if (Pos < _len && _src[Pos] == (byte)'"')
            {
                string s = Encoding.ASCII.GetString(_src, start, Pos - start);
                Pos++;
                return s;
            }
            var sb = new StringBuilder();
            sb.Append(Encoding.ASCII.GetString(_src, start, Pos - start));
            while (Pos < _len)
            {
                byte c = _src[Pos++];
                if (c == (byte)'"') return sb.ToString();
                if (c == (byte)'\\')
                {
                    if (Pos >= _len) return null;
                    byte esc = _src[Pos++];
                    switch (esc)
                    {
                        case (byte)'"': sb.Append('"'); break;
                        case (byte)'\\': sb.Append('\\'); break;
                        case (byte)'/': sb.Append('/'); break;
                        case (byte)'b': sb.Append('\b'); break;
                        case (byte)'f': sb.Append('\f'); break;
                        case (byte)'n': sb.Append('\n'); break;
                        case (byte)'r': sb.Append('\r'); break;
                        case (byte)'t': sb.Append('\t'); break;
                        default: return null;
                    }
                }
                else
                {
                    sb.Append((char)c);
                }
            }
            return null;
        }

        JVal ParseArray()
        {
            Pos++; // '['
            SkipWS();
            var items = new List<JVal>();
            if (Pos < _len && _src[Pos] == (byte)']')
            {
                Pos++;
                return JVal.OfArr(items);
            }
            while (true)
            {
                JVal v = ParseValue();
                if (v == null) return null;
                items.Add(v);
                SkipWS();
                if (Pos >= _len) return null;
                if (_src[Pos] == (byte)',')
                {
                    Pos++;
                    continue;
                }
                if (_src[Pos] == (byte)']')
                {
                    Pos++;
                    return JVal.OfArr(items);
                }
                return null;
            }
        }

        JVal ParseObject()
        {
            Pos++; // '{'
            SkipWS();
            var entries = new List<JKV>();
            if (Pos < _len && _src[Pos] == (byte)'}')
            {
                Pos++;
                return JVal.OfObj(entries);
            }
            while (true)
            {
                SkipWS();
                string k = ParseString();
                if (k == null) return null;
                SkipWS();
                if (Pos >= _len || _src[Pos] != (byte)':') return null;
                Pos++;
                JVal v = ParseValue();
                if (v == null) return null;
                entries.Add(new JKV(k, v));
                SkipWS();
                if (Pos >= _len) return null;
                if (_src[Pos] == (byte)',')
                {
                    Pos++;
                    continue;
                }
                if (_src[Pos] == (byte)'}')
                {
                    Pos++;
                    return JVal.OfObj(entries);
                }
                return null;
            }
        }
    }

    static ulong _walkNodes;
    static ulong _walkIntSum;

    static void Walk(JVal v)
    {
        switch (v.Kind)
        {
            case JNull:
            case JBool:
            case JStr:
                _walkNodes++;
                break;
            case JInt:
                _walkNodes++;
                _walkIntSum += (ulong)v.IVal;
                break;
            case JArr:
                _walkNodes++;
                for (int i = 0; i < v.ArrVal.Count; i++) Walk(v.ArrVal[i]);
                break;
            case JObj:
                _walkNodes++;
                for (int i = 0; i < v.ObjVal.Count; i++) Walk(v.ObjVal[i].Val);
                break;
        }
    }

    static void AppendEscapedString(ByteBuf dst, string s)
    {
        dst.Add((byte)'"');
        for (int i = 0; i < s.Length; i++)
        {
            char c = s[i];
            switch (c)
            {
                case '"': dst.AddAscii("\\\""); break;
                case '\\': dst.AddAscii("\\\\"); break;
                case '\b': dst.AddAscii("\\b"); break;
                case '\f': dst.AddAscii("\\f"); break;
                case '\n': dst.AddAscii("\\n"); break;
                case '\r': dst.AddAscii("\\r"); break;
                case '\t': dst.AddAscii("\\t"); break;
                default: dst.Add((byte)c); break;
            }
        }
        dst.Add((byte)'"');
    }

    static void Serialize(ByteBuf dst, JVal v)
    {
        switch (v.Kind)
        {
            case JNull:
                dst.AddAscii("null");
                break;
            case JBool:
                dst.AddAscii(v.BVal ? "true" : "false");
                break;
            case JInt:
                dst.AddInt(v.IVal);
                break;
            case JStr:
                AppendEscapedString(dst, v.SVal);
                break;
            case JArr:
                dst.Add((byte)'[');
                for (int i = 0; i < v.ArrVal.Count; i++)
                {
                    if (i > 0) dst.Add((byte)',');
                    Serialize(dst, v.ArrVal[i]);
                }
                dst.Add((byte)']');
                break;
            case JObj:
                dst.Add((byte)'{');
                for (int i = 0; i < v.ObjVal.Count; i++)
                {
                    if (i > 0) dst.Add((byte)',');
                    var kv = v.ObjVal[i];
                    AppendEscapedString(dst, kv.Key);
                    dst.Add((byte)':');
                    Serialize(dst, kv.Val);
                }
                dst.Add((byte)'}');
                break;
        }
    }

    static ByteBuf GenerateJSON(int n)
    {
        var buf = new ByteBuf(n * 112 + 32);
        buf.AddAscii("{\"items\":[");
        for (int i = 0; i < n; i++)
        {
            if (i > 0) buf.Add((byte)',');
            buf.AddAscii("{\"id\":");
            buf.AddInt(i);
            if ((i & 1) == 0)
                buf.AddAscii(",\"active\":true,\"name\":\"item_");
            else
                buf.AddAscii(",\"active\":false,\"name\":\"item_");
            buf.AddInt(i);
            buf.AddAscii("\",\"tags\":[");
            buf.AddInt(i % 7);
            buf.Add((byte)',');
            buf.AddInt((i + 1) % 7);
            buf.Add((byte)',');
            buf.AddInt((i + 2) % 7);
            buf.AddAscii("],\"meta\":{\"score\":");
            buf.AddInt((i * 37L + 11L) % 10000L);
            buf.AddAscii(",\"opt\":");
            if (i % 5 == 0)
            {
                buf.AddAscii("null}}");
            }
            else
            {
                buf.AddInt((i * 17L + 3L) % 1000L);
                buf.AddAscii("}}");
            }
        }
        buf.AddAscii("],\"count\":");
        buf.AddInt(n);
        buf.Add((byte)'}');
        return buf;
    }

    static ulong Fnv1a64(byte[] data, int len)
    {
        ulong h = 0xCBF29CE484222325UL;
        const ulong prime = 1099511628211UL;
        for (int i = 0; i < len; i++)
        {
            h ^= data[i];
            h *= prime;
        }
        return h;
    }

    static string Solve(int n)
    {
        ByteBuf s = GenerateJSON(n);
        var p = new Parser(s.Data, s.Len);
        JVal ast = p.ParseValue();
        if (ast == null) return null;
        p.SkipWS();
        if (p.Pos != s.Len) return null;

        _walkNodes = 0UL;
        _walkIntSum = 0UL;
        Walk(ast);

        var s2 = new ByteBuf(s.Len);
        Serialize(s2, ast);
        if (!s2.EqualsBytes(s.Data, s.Len)) return null;

        ulong hash = Fnv1a64(s2.Data, s2.Len);
        return string.Format(
            CultureInfo.InvariantCulture,
            "{0} {1} {2} {3}\n",
            s2.Len, _walkNodes, _walkIntSum,
            hash.ToString("x16", CultureInfo.InvariantCulture)
        );
    }

    static int Main(string[] args)
    {
        int n = 50;
        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))
        {
            if (int.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out int v) && v >= 0)
                n = v;
        }

        int iters = 0;
        string rawIters = Environment.GetEnvironmentVariable("BENCH_ITERS");
        if (!string.IsNullOrEmpty(rawIters) && int.TryParse(rawIters.Trim(), NumberStyles.Integer, CultureInfo.InvariantCulture, out int parsed) && parsed > 0)
            iters = parsed;
        string result;
        if (iters > 0)
        {
            double nsPerTick = 1e9 / Stopwatch.Frequency;
            result = null;
            for (int iter = 0; iter < iters; iter++)
            {
                long t0 = Stopwatch.GetTimestamp();
                result = Solve(n);
                if (result == null) return 1;
                long dt = (long)((Stopwatch.GetTimestamp() - t0) * nsPerTick);
                Console.Error.Write("ITER_NS " + dt.ToString(CultureInfo.InvariantCulture) + "\n");
            }
        }
        else
        {
            result = Solve(n);
            if (result == null) return 1;
        }
        Console.Write(result);
        return 0;
    }
}
