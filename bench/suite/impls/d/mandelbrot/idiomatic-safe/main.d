import std.conv : to;
import std.stdio : stdout, writef;

void renderImage(int n, size_t rowBytes, ubyte[] img) @safe pure nothrow @nogc {
    double invN = 2.0 / cast(double) n;
    foreach (y; 0 .. n) {
        double ci = cast(double) y * invN - 1.0;
        auto row = img[cast(size_t) y * rowBytes .. cast(size_t) (y + 1) * rowBytes];
        ubyte byteAcc = 0;
        int bitNum = 0;
        size_t outIdx = 0;

        foreach (x; 0 .. n) {
            double cr = cast(double) x * invN - 1.5;
            double zr = 0.0;
            double zi = 0.0;
            ubyte inside = 1;

            foreach (iter; 0 .. 50) {
                double tr = zr * zr;
                double ti = zi * zi;
                if (tr + ti > 4.0) {
                    inside = 0;
                    break;
                }
                zi = (zr + zr) * zi + ci;
                zr = tr - ti + cr;
            }
            if (inside && (zr * zr + zi * zi > 4.0)) {
                inside = 0;
            }

            byteAcc = cast(ubyte) ((byteAcc << 1) | inside);
            bitNum++;
            if (bitNum == 8) {
                row[outIdx++] = byteAcc;
                byteAcc = 0;
                bitNum = 0;
            }
        }

        if (bitNum != 0) {
            row[outIdx++] = cast(ubyte) (byteAcc << (8 - bitNum));
        }
    }
}

void main(string[] args) {
    int n = (args.length > 1) ? to!int(args[1]) : 200;
    size_t rowBytes = cast(size_t) ((n + 7) / 8);
    ubyte[] img = new ubyte[](cast(size_t) n * rowBytes);

    renderImage(n, rowBytes, img);
    writef("P4\n%d %d\n", n, n);
    stdout.rawWrite(img);
}
