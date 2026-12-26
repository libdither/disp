import std.conv : to;
import std.math : sqrt;
import std.stdio : writefln;

enum double PI = 3.141592653589793;
enum double SOLAR_MASS = 4.0 * PI * PI;
enum double DAYS_PER_YEAR = 365.24;

struct Body {
    double x;
    double y;
    double z;
    double vx;
    double vy;
    double vz;
    double mass;
}

Body[5] initBodies() @safe pure nothrow @nogc {
    Body[5] bodies = [
        Body(
            0.0, 0.0, 0.0,
            0.0, 0.0, 0.0,
            SOLAR_MASS
        ),
        Body(
            4.84143144246472090e+00,
            -1.16032004402742839e+00,
            -1.03622044471123109e-01,
            1.66007664274403694e-03 * DAYS_PER_YEAR,
            7.69901118419740425e-03 * DAYS_PER_YEAR,
            -6.90460016972063023e-05 * DAYS_PER_YEAR,
            9.54791938424326609e-04 * SOLAR_MASS
        ),
        Body(
            8.34336671824457987e+00,
            4.12479856412430479e+00,
            -4.03523417114321381e-01,
            -2.76742510726862411e-03 * DAYS_PER_YEAR,
            4.99852801234917238e-03 * DAYS_PER_YEAR,
            2.30417297573763929e-05 * DAYS_PER_YEAR,
            2.85885980666130812e-04 * SOLAR_MASS
        ),
        Body(
            1.28943695621391310e+01,
            -1.51111514016986312e+01,
            -2.23307578892655734e-01,
            2.96460137564761618e-03 * DAYS_PER_YEAR,
            2.37847173959480950e-03 * DAYS_PER_YEAR,
            -2.96589568540237556e-05 * DAYS_PER_YEAR,
            4.36624404335156298e-05 * SOLAR_MASS
        ),
        Body(
            1.53796971148509165e+01,
            -2.59193146099879641e+01,
            1.79258772950371181e-01,
            2.68067772490389322e-03 * DAYS_PER_YEAR,
            1.62824170038242295e-03 * DAYS_PER_YEAR,
            -9.51592254519715870e-05 * DAYS_PER_YEAR,
            5.15138902046611451e-05 * SOLAR_MASS
        ),
    ];
    return bodies;
}

void offsetMomentum(ref Body[5] bodies) @safe pure nothrow @nogc {
    double px = 0.0;
    double py = 0.0;
    double pz = 0.0;
    foreach (ref b; bodies) {
        px += b.vx * b.mass;
        py += b.vy * b.mass;
        pz += b.vz * b.mass;
    }
    bodies[0].vx = -px / SOLAR_MASS;
    bodies[0].vy = -py / SOLAR_MASS;
    bodies[0].vz = -pz / SOLAR_MASS;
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
            double dmj = bodies[j].mass * mag;
            double dmi = bodies[i].mass * mag;
            bodies[i].vx -= dx * dmj;
            bodies[i].vy -= dy * dmj;
            bodies[i].vz -= dz * dmj;
            bodies[j].vx += dx * dmi;
            bodies[j].vy += dy * dmi;
            bodies[j].vz += dz * dmi;
        }
    }
    foreach (ref b; bodies) {
        b.x += dt * b.vx;
        b.y += dt * b.vy;
        b.z += dt * b.vz;
    }
}

void main(string[] args) @safe {
    long n = (args.length > 1) ? to!long(args[1]) : 1000;
    auto bodies = initBodies();
    offsetMomentum(bodies);

    writefln("%.9f", energy(bodies));
    for (long step = 0; step < n; step++) {
        advance(bodies, 0.01);
    }
    writefln("%.9f", energy(bodies));
}
