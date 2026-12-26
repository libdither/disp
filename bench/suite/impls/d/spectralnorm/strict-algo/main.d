import std.conv : to;
import std.math : sqrt;
import std.stdio : writefln;

double evalA(long i, long j) @safe pure nothrow @nogc {
    long ij = i + j;
    return 1.0 / cast(double) (((ij * (ij + 1)) >> 1) + i + 1);
}

void mulAv(const double[] u, double[] outVec) @safe pure nothrow @nogc {
    const size_t n = u.length;
    foreach (i; 0 .. n) {
        double s = 0.0;
        const long li = cast(long) i;
        foreach (j; 0 .. n) {
            s += evalA(li, cast(long) j) * u[j];
        }
        outVec[i] = s;
    }
}

void mulAtv(const double[] u, double[] outVec) @safe pure nothrow @nogc {
    const size_t n = u.length;
    foreach (i; 0 .. n) {
        double s = 0.0;
        const long li = cast(long) i;
        foreach (j; 0 .. n) {
            s += evalA(cast(long) j, li) * u[j];
        }
        outVec[i] = s;
    }
}

void mulAtAv(const double[] u, double[] outVec, double[] tmp) @safe pure nothrow @nogc {
    mulAv(u, tmp);
    mulAtv(tmp, outVec);
}

void main(string[] args) @safe {
    size_t n = (args.length > 1) ? to!size_t(args[1]) : 100;
    double[] u = new double[](n);
    double[] v = new double[](n);
    double[] tmp = new double[](n);
    u[] = 1.0;
    v[] = 0.0;

    foreach (_; 0 .. 10) {
        mulAtAv(u, v, tmp);
        mulAtAv(v, u, tmp);
    }

    double vBv = 0.0;
    double vv = 0.0;
    foreach (i; 0 .. n) {
        vBv += u[i] * v[i];
        vv += v[i] * v[i];
    }

    writefln("%.9f", sqrt(vBv / vv));
}
