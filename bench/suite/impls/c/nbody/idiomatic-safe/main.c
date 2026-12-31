#include <math.h>
#include <stdio.h>
#include <stdlib.h>

enum { NBODIES = 5 };

static const double SOLAR_MASS = 4.0 * 3.141592653589793 * 3.141592653589793;
static const double DAYS_PER_YEAR = 365.24;

typedef struct System {
    double x[NBODIES];
    double y[NBODIES];
    double z[NBODIES];
    double vx[NBODIES];
    double vy[NBODIES];
    double vz[NBODIES];
    double mass[NBODIES];
} System;

static void init_system(System *s) {
    s->x[0] = 0.0;
    s->y[0] = 0.0;
    s->z[0] = 0.0;
    s->vx[0] = 0.0;
    s->vy[0] = 0.0;
    s->vz[0] = 0.0;
    s->mass[0] = SOLAR_MASS;

    s->x[1] = 4.84143144246472090e+00;
    s->y[1] = -1.16032004402742839e+00;
    s->z[1] = -1.03622044471123109e-01;
    s->vx[1] = 1.66007664274403694e-03 * DAYS_PER_YEAR;
    s->vy[1] = 7.69901118419740425e-03 * DAYS_PER_YEAR;
    s->vz[1] = -6.90460016972063023e-05 * DAYS_PER_YEAR;
    s->mass[1] = 9.54791938424326609e-04 * SOLAR_MASS;

    s->x[2] = 8.34336671824457987e+00;
    s->y[2] = 4.12479856412430479e+00;
    s->z[2] = -4.03523417114321381e-01;
    s->vx[2] = -2.76742510726862411e-03 * DAYS_PER_YEAR;
    s->vy[2] = 4.99852801234917238e-03 * DAYS_PER_YEAR;
    s->vz[2] = 2.30417297573763929e-05 * DAYS_PER_YEAR;
    s->mass[2] = 2.85885980666130812e-04 * SOLAR_MASS;

    s->x[3] = 1.28943695621391310e+01;
    s->y[3] = -1.51111514016986312e+01;
    s->z[3] = -2.23307578892655734e-01;
    s->vx[3] = 2.96460137564761618e-03 * DAYS_PER_YEAR;
    s->vy[3] = 2.37847173959480950e-03 * DAYS_PER_YEAR;
    s->vz[3] = -2.96589568540237556e-05 * DAYS_PER_YEAR;
    s->mass[3] = 4.36624404335156298e-05 * SOLAR_MASS;

    s->x[4] = 1.53796971148509165e+01;
    s->y[4] = -2.59193146099879641e+01;
    s->z[4] = 1.79258772950371181e-01;
    s->vx[4] = 2.68067772490389322e-03 * DAYS_PER_YEAR;
    s->vy[4] = 1.62824170038242295e-03 * DAYS_PER_YEAR;
    s->vz[4] = -9.51592254519715870e-05 * DAYS_PER_YEAR;
    s->mass[4] = 5.15138902046611451e-05 * SOLAR_MASS;

    double px = 0.0;
    double py = 0.0;
    double pz = 0.0;
    for (int i = 0; i < NBODIES; i++) {
        px += s->vx[i] * s->mass[i];
        py += s->vy[i] * s->mass[i];
        pz += s->vz[i] * s->mass[i];
    }
    s->vx[0] = -px / SOLAR_MASS;
    s->vy[0] = -py / SOLAR_MASS;
    s->vz[0] = -pz / SOLAR_MASS;
}

static double energy(const System *s) {
    double e = 0.0;
    for (int i = 0; i < NBODIES; i++) {
        e += 0.5 * s->mass[i] * (s->vx[i] * s->vx[i] + s->vy[i] * s->vy[i] + s->vz[i] * s->vz[i]);
        for (int j = i + 1; j < NBODIES; j++) {
            double dx = s->x[i] - s->x[j];
            double dy = s->y[i] - s->y[j];
            double dz = s->z[i] - s->z[j];
            double dist = sqrt(dx * dx + dy * dy + dz * dz);
            e -= (s->mass[i] * s->mass[j]) / dist;
        }
    }
    return e;
}

static void advance(System *s, double dt) {
    for (int i = 0; i < NBODIES; i++) {
        double xi = s->x[i];
        double yi = s->y[i];
        double zi = s->z[i];
        double mi = s->mass[i];
        for (int j = i + 1; j < NBODIES; j++) {
            double dx = xi - s->x[j];
            double dy = yi - s->y[j];
            double dz = zi - s->z[j];
            double d2 = dx * dx + dy * dy + dz * dz;
            double mag = dt / (d2 * sqrt(d2));
            double mj = s->mass[j];
            s->vx[i] -= (dx * mj) * mag;
            s->vy[i] -= (dy * mj) * mag;
            s->vz[i] -= (dz * mj) * mag;
            s->vx[j] += (dx * mi) * mag;
            s->vy[j] += (dy * mi) * mag;
            s->vz[j] += (dz * mi) * mag;
        }
    }
    for (int i = 0; i < NBODIES; i++) {
        s->x[i] += dt * s->vx[i];
        s->y[i] += dt * s->vy[i];
        s->z[i] += dt * s->vz[i];
    }
}

int main(int argc, char **argv) {
    long long n = 1000;
    if (argc > 1 && argv[1][0] != '\0') {
        char *end = NULL;
        long long parsed = strtoll(argv[1], &end, 10);
        if (end != argv[1]) {
            n = parsed;
        }
    }
    if (n < 0) {
        return 1;
    }

    System sys;
    init_system(&sys);

    printf("%.9f\n", energy(&sys));
    for (long long step = 0; step < n; step++) {
        advance(&sys, 0.01);
    }
    printf("%.9f\n", energy(&sys));
    return 0;
}
