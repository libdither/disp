import std.conv : to;
import std.stdio : writefln;

struct Result {
    long checksum;
    int maxFlips;
}

Result fannkuch(int n) @safe pure nothrow {
    int[] perm = new int[](n);
    int[] perm1 = new int[](n);
    int[] count = new int[](n);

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

        foreach (i; 0 .. n) {
            perm[i] = perm1[i];
        }

        int flips = 0;
        int k;
        while ((k = perm[0]) != 0) {
            int k2 = (k + 1) >> 1;
            foreach (i; 0 .. k2) {
                int tmp = perm[i];
                perm[i] = perm[k - i];
                perm[k - i] = tmp;
            }
            flips++;
        }

        if (flips > maxFlips) {
            maxFlips = flips;
        }
        checksum += cast(long) sign * flips;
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
            count[r]--;
            if (count[r] > 0) {
                break;
            }
            r++;
        }
    }
}

void main(string[] args) @safe {
    int n = (args.length > 1) ? to!int(args[1]) : 7;
    auto res = fannkuch(n);
    writefln("%d\nPfannkuchen(%d) = %d", res.checksum, n, res.maxFlips);
}
