import std.conv : to;
import std.math : sqrt;
import std.stdio : writefln;

struct System {
    double[5] x;
    double[5] y;
    double[5] z;
    double[5] vx;
    double[5] vy;
    double[5] vz;
    double[5] mass;
}

static double mul64(double a, double b) @safe pure nothrow @nogc {
    return a * b;
}

System initSystem() @safe pure nothrow @nogc {
    double pi = 3.141592653589793;
    double solarMass = mul64(mul64(4.0, pi), pi);
    double daysPerYear = 365.24;
    System s;
    s.x = [
        0.0,
        4.84143144246472090e+00,
        8.34336671824457987e+00,
        1.28943695621391310e+01,
        1.53796971148509165e+01,
    ];
    s.y = [
        0.0,
        -1.16032004402742839e+00,
        4.12479856412430479e+00,
        -1.51111514016986312e+01,
        -2.59193146099879641e+01,
    ];
    s.z = [
        0.0,
        -1.03622044471123109e-01,
        -4.03523417114321381e-01,
        -2.23307578892655734e-01,
        1.79258772950371181e-01,
    ];
    s.vx = [
        0.0,
        mul64(1.66007664274403694e-03, daysPerYear),
        mul64(-2.76742510726862411e-03, daysPerYear),
        mul64(2.96460137564761618e-03, daysPerYear),
        mul64(2.68067772490389322e-03, daysPerYear),
    ];
    s.vy = [
        0.0,
        mul64(7.69901118419740425e-03, daysPerYear),
        mul64(4.99852801234917238e-03, daysPerYear),
        mul64(2.37847173959480950e-03, daysPerYear),
        mul64(1.62824170038242295e-03, daysPerYear),
    ];
    s.vz = [
        0.0,
        mul64(-6.90460016972063023e-05, daysPerYear),
        mul64(2.30417297573763929e-05, daysPerYear),
        mul64(-2.96589568540237556e-05, daysPerYear),
        mul64(-9.51592254519715870e-05, daysPerYear),
    ];
    s.mass = [
        solarMass,
        mul64(9.54791938424326609e-04, solarMass),
        mul64(2.85885980666130812e-04, solarMass),
        mul64(4.36624404335156298e-05, solarMass),
        mul64(5.15138902046611451e-05, solarMass),
    ];

    double px = 0.0;
    double py = 0.0;
    double pz = 0.0;
    foreach (i; 0 .. 5) {
        px += s.vx[i] * s.mass[i];
        py += s.vy[i] * s.mass[i];
        pz += s.vz[i] * s.mass[i];
    }
    s.vx[0] = -px / solarMass;
    s.vy[0] = -py / solarMass;
    s.vz[0] = -pz / solarMass;
    return s;
}

double energy(const ref System s) @safe pure nothrow @nogc {
    double e = 0.0;
    foreach (i; 0 .. 5) {
        e += 0.5 * s.mass[i] * (s.vx[i] * s.vx[i] + s.vy[i] * s.vy[i] + s.vz[i] * s.vz[i]);
        foreach (j; i + 1 .. 5) {
            double dx = s.x[i] - s.x[j];
            double dy = s.y[i] - s.y[j];
            double dz = s.z[i] - s.z[j];
            double dist = sqrt(dx * dx + dy * dy + dz * dz);
            e -= (s.mass[i] * s.mass[j]) / dist;
        }
    }
    return e;
}

void advance(ref System s, double dt) @safe pure nothrow @nogc {
    foreach (i; 0 .. 5) {
        double xi = s.x[i];
        double yi = s.y[i];
        double zi = s.z[i];
        double mi = s.mass[i];
        foreach (j; i + 1 .. 5) {
            double dx = xi - s.x[j];
            double dy = yi - s.y[j];
            double dz = zi - s.z[j];
            double d2 = dx * dx + dy * dy + dz * dz;
            double mag = dt / (d2 * sqrt(d2));
            double mj = s.mass[j];
            s.vx[i] -= (dx * mj) * mag;
            s.vy[i] -= (dy * mj) * mag;
            s.vz[i] -= (dz * mj) * mag;
            s.vx[j] += (dx * mi) * mag;
            s.vy[j] += (dy * mi) * mag;
            s.vz[j] += (dz * mi) * mag;
        }
    }
    foreach (i; 0 .. 5) {
        s.x[i] += dt * s.vx[i];
        s.y[i] += dt * s.vy[i];
        s.z[i] += dt * s.vz[i];
    }
}

void main(string[] args) @safe {
    long n = (args.length > 1 && args[1].length > 0) ? to!long(args[1]) : 1000;
    auto sys = initSystem();

    writefln("%.9f", energy(sys));
    for (long step = 0; step < n; step++) {
        advance(sys, 0.01);
    }
    writefln("%.9f", energy(sys));
}
