using System;
using System.Globalization;
using System.IO;
using System.Numerics;
using System.Runtime.CompilerServices;
using System.Text;

namespace BenchIO {
  public class __default {
    public static byte[] ReadStdinBytes() {
      using var ms = new MemoryStream();
      using var stdin = Console.OpenStandardInput();
      stdin.CopyTo(ms);
      return ms.ToArray();
    }

    public static void WriteStdoutBytes(byte[] buf, BigInteger len) {
      int n = (int)len;
      if (n <= 0) return;
      using var stdout = Console.OpenStandardOutput();
      stdout.Write(buf, 0, n);
      stdout.Flush();
    }

    public static void WriteStdoutString(Dafny.ISequence<Dafny.Rune> s) {
      string str = s.ToVerbatimString(false);
      byte[] bytes = Encoding.UTF8.GetBytes(str);
      using var stdout = Console.OpenStandardOutput();
      stdout.Write(bytes, 0, bytes.Length);
      stdout.Flush();
    }
  }
}

namespace BenchF64 {
  public readonly struct F64 {
    public readonly double V;
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public F64(double v) { V = v; }
  }

  public class __default {
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static F64 Zero() => new F64(0.0);

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static F64 FromInt(BigInteger x) => new F64((double)x);

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static F64 FromU64(ulong x) => new F64((double)x);

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static F64 FromBits(ulong bits) => new F64(BitConverter.Int64BitsToDouble((long)bits));

    public static F64 Parse(Dafny.ISequence<Dafny.Rune> s) =>
      new F64(double.Parse(s.ToVerbatimString(false), CultureInfo.InvariantCulture));

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static F64 Add(F64 a, F64 b) => new F64(a.V + b.V);

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static F64 Sub(F64 a, F64 b) => new F64(a.V - b.V);

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static F64 Mul(F64 a, F64 b) => new F64(a.V * b.V);

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static F64 Div(F64 a, F64 b) => new F64(a.V / b.V);

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static F64 Neg(F64 a) => new F64(-a.V);

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static F64 Sqrt(F64 a) => new F64(Math.Sqrt(a.V));

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool Lt(F64 a, F64 b) => a.V < b.V;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool Le(F64 a, F64 b) => a.V <= b.V;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool Gt(F64 a, F64 b) => a.V > b.V;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool Ge(F64 a, F64 b) => a.V >= b.V;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static BigInteger ToInt(F64 a) => new BigInteger(Math.Truncate(a.V));

    public static Dafny.ISequence<Dafny.Rune> ToFixed9(F64 a) =>
      Dafny.Sequence<Dafny.Rune>.UnicodeFromString(a.V.ToString("F9", CultureInfo.InvariantCulture));
  }
}
