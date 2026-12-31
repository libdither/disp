import std.conv : to;
import std.math : sqrt;
import std.stdio : writefln;

struct Body {
    double x;
    double y;
    double z;
    double vx;
    double vy;
    double vz;
    double mass;
}

static double mul64(double a, double b) @safe pure nothrow @nogc {
    return a * b;
}

Body[5] initBodies() @safe pure nothrow @nogc {
    double pi = 3.141592653589793;
    double solarMass = mul64(mul64(4.0, pi), pi);
    double daysPerYear = 365.24;
    Body[5] bodies = [
        Body(
            0.0, 0.0, 0.0,
            0.0, 0.0, 0.0,
            solarMass
        ),
        Body(
            4.84143144246472090e+00,
            -1.16032004402742839e+00,
            -1.03622044471123109e-01,
            mul64(1.66007664274403694e-03, daysPerYear),
            mul64(7.69901118419740425e-03, daysPerYear),
            mul64(-6.90460016972063023e-05, daysPerYear),
            mul64(9.54791938424326609e-04, solarMass)
        ),
        Body(
            8.34336671824457987e+00,
            4.12479856412430479e+00,
            -4.03523417114321381e-01,
            mul64(-2.76742510726862411e-03, daysPerYear),
            mul64(4.99852801234917238e-03, daysPerYear),
            mul64(2.30417297573763929e-05, daysPerYear),
            mul64(2.85885980666130812e-04, solarMass)
        ),
        Body(
            1.28943695621391310e+01,
            -1.51111514016986312e+01,
            -2.23307578892655734e-01,
            mul64(2.96460137564761618e-03, daysPerYear),
            mul64(2.37847173959480950e-03, daysPerYear),
            mul64(-2.96589568540237556e-05, daysPerYear),
            mul64(4.36624404335156298e-05, solarMass)
        ),
        Body(
            1.53796971148509165e+01,
            -2.59193146099879641e+01,
            1.79258772950371181e-01,
            mul64(2.68067772490389322e-03, daysPerYear),
            mul64(1.62824170038242295e-03, daysPerYear),
            mul64(-9.51592254519715870e-05, daysPerYear),
            mul64(5.15138902046611451e-05, solarMass)
        ),
    ];
    return bodies;
}

void offsetMomentum(ref Body[5] bodies) @safe pure nothrow @nogc {
    double solarMass = bodies[0].mass;
    double px = 0.0;
    double py = 0.0;
    double pz = 0.0;
    foreach (ref b; bodies) {
        px += b.vx * b.mass;
        py += b.vy * b.mass;
        pz += b.vz * b.mass;
    }
    bodies[0].vx = -px / solarMass;
    bodies[0].vy = -py / solarMass;
    bodies[0].vz = -pz / solarMass;
}

double energy(const ref Body[5] bodies) @safe pure nothrow @nogc {
    double e = 0.0;
    foreach (i; 0 .. 5) {
        const bi = bodies[i];
        e += 0.5 * bi.mass * (bi.vx * bi.vx + bi.vy * bi.vy + bi.vz * bi.vz);
        foreach (j; i + 1 .. 5) {
            const bj = bodies[j];
            double dx = bi.x - bj.x;
            double dy = bi.y - bj.y;
            double dz = bi.z - bj.z;
            double dist = sqrt(dx * dx + dy * dy + dz * dz);
            e -= (bi.mass * bj.mass) / dist;
        }
    }
    return e;
}

void advance(ref Body[5] bodies, double dt) @safe pure nothrow @nogc {
    foreach (i; 0 .. 5) {
        foreach (j; i + 1 .. 5) {
            double dx = bodies[i].x - bodies[j].x;
            double dy = bodies[i].y - bodies[j].y;
            double dz = bodies[i].z - bodies[j].z;
            double d2 = dx * dx + dy * dy + dz * dz;
            double mag = dt / (d2 * sqrt(d2));
            double mj = bodies[j].mass;
            double mi = bodies[i].mass;
            bodies[i].vx -= (dx * mj) * mag;
            bodies[i].vy -= (dy * mj) * mag;
            bodies[i].vz -= (dz * mj) * mag;
            bodies[j].vx += (dx * mi) * mag;
            bodies[j].vy += (dy * mi) * mag;
            bodies[j].vz += (dz * mi) * mag;
        }
    }
    foreach (ref b; bodies) {
        b.x += dt * b.vx;
        b.y += dt * b.vy;
        b.z += dt * b.vz;
    }
}

void main(string[] args) @safe {
    long n = (args.length > 1 && args[1].length > 0) ? to!long(args[1]) : 1000;
    auto bodies = initBodies();
    offsetMomentum(bodies);

    writefln("%.9f", energy(bodies));
    for (long step = 0; step < n; step++) {
        advance(bodies, 0.01);
    }
    writefln("%.9f", energy(bodies));
}
