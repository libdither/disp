import std.conv : to;
import std.stdio : writefln;

struct Result {
    long checksum;
    int maxFlips;
}

Result runFannkuch(int[] perm, int[] perm1, int[] count) @safe pure nothrow @nogc {
    int n = cast(int) perm1.length;
    foreach (i; 0 .. n) {
        perm1[i] = i;
    }

    int r = n;
    int maxFlips = 0;
    long checksum = 0;
    int sign = 1;

    while (true) {
        while (r != 1) {
            count[r - 1] = r;
            r--;
        }

        int flips = 0;
        if (perm1[0] != 0) {
            perm[] = perm1[];
            int k;
            while ((k = perm[0]) != 0) {
                int lo = 0;
                int hi = k;
                while (lo < hi) {
                    int tmp = perm[lo];
                    perm[lo] = perm[hi];
                    perm[hi] = tmp;
                    lo++;
                    hi--;
                }
                flips++;
            }
            if (flips > maxFlips) {
                maxFlips = flips;
            }
            checksum += cast(long) sign * flips;
        }
        sign = -sign;

        while (true) {
            if (r == n) {
                return Result(checksum, maxFlips);
            }
            int p0 = perm1[0];
            foreach (i; 0 .. r) {
                perm1[i] = perm1[i + 1];
            }
            perm1[r] = p0;
            if (--count[r] > 0) {
                break;
            }
            r++;
        }
    }
}

Result fannkuch(int n) @safe pure nothrow {
    if (n <= 64) {
        int[64] permBuf;
        int[64] perm1Buf;
        int[64] countBuf;
        return runFannkuch(permBuf[0 .. n], perm1Buf[0 .. n], countBuf[0 .. n]);
    }
    return runFannkuch(new int[](n), new int[](n), new int[](n));
}

void main(string[] args) @safe {
    int n = (args.length > 1) ? to!int(args[1]) : 7;
    auto res = fannkuch(n);
    writefln("%d\nPfannkuchen(%d) = %d", res.checksum, n, res.maxFlips);
}
