#![forbid(unsafe_code)]
#[allow(unused_imports)]
use vstd::prelude::*;

const PI: f64 = 3.141592653589793;
const SOLAR_MASS: f64 = 4.0 * PI * PI;
const DAYS_PER_YEAR: f64 = 365.24;

struct System {
    x: [f64; 5],
    y: [f64; 5],
    z: [f64; 5],
    vx: [f64; 5],
    vy: [f64; 5],
    vz: [f64; 5],
    m: [f64; 5],
}

fn solar_system() -> System {
    let mut s = System {
        x: [
            0.0,
            4.84143144246472090e+00,
            8.34336671824457987e+00,
            1.28943695621391310e+01,
            1.53796971148509165e+01,
        ],
        y: [
            0.0,
            -1.16032004402742839e+00,
            4.12479856412430479e+00,
            -1.51111514016986312e+01,
            -2.59193146099879641e+01,
        ],
        z: [
            0.0,
            -1.03622044471123109e-01,
            -4.03523417114321381e-01,
            -2.23307578892655734e-01,
            1.79258772950371181e-01,
        ],
        vx: [
            0.0,
            1.66007664274403694e-03 * DAYS_PER_YEAR,
            -2.76742510726862411e-03 * DAYS_PER_YEAR,
            2.96460137564761618e-03 * DAYS_PER_YEAR,
            2.68067772490389322e-03 * DAYS_PER_YEAR,
        ],
        vy: [
            0.0,
            7.69901118419740425e-03 * DAYS_PER_YEAR,
            4.99852801234917238e-03 * DAYS_PER_YEAR,
            2.37847173959480950e-03 * DAYS_PER_YEAR,
            1.62824170038242295e-03 * DAYS_PER_YEAR,
        ],
        vz: [
            0.0,
            -6.90460016972063023e-05 * DAYS_PER_YEAR,
            2.30417297573763929e-05 * DAYS_PER_YEAR,
            -2.96589568540237556e-05 * DAYS_PER_YEAR,
            -9.51592254519715870e-05 * DAYS_PER_YEAR,
        ],
        m: [
            SOLAR_MASS,
            9.54791938424326609e-04 * SOLAR_MASS,
            2.85885980666130812e-04 * SOLAR_MASS,
            4.36624404335156298e-05 * SOLAR_MASS,
            5.15138902046611451e-05 * SOLAR_MASS,
        ],
    };
    let mut px = 0.0;
    let mut py = 0.0;
    let mut pz = 0.0;
    for i in 0..5 {
        px += s.vx[i] * s.m[i];
        py += s.vy[i] * s.m[i];
        pz += s.vz[i] * s.m[i];
    }
    s.vx[0] = -px / SOLAR_MASS;
    s.vy[0] = -py / SOLAR_MASS;
    s.vz[0] = -pz / SOLAR_MASS;
    s
}

fn energy(s: &System) -> f64 {
    let mut e = 0.0;
    for i in 0..5 {
        e += 0.5 * s.m[i] * (s.vx[i] * s.vx[i] + s.vy[i] * s.vy[i] + s.vz[i] * s.vz[i]);
        for j in (i + 1)..5 {
            let dx = s.x[i] - s.x[j];
            let dy = s.y[i] - s.y[j];
            let dz = s.z[i] - s.z[j];
            e -= (s.m[i] * s.m[j]) / (dx * dx + dy * dy + dz * dz).sqrt();
        }
    }
    e
}

#[inline(always)]
fn pair(s: &mut System, i: usize, j: usize, dt: f64) {
    let dx = s.x[i] - s.x[j];
    let dy = s.y[i] - s.y[j];
    let dz = s.z[i] - s.z[j];
    let dsq = dx * dx + dy * dy + dz * dz;
    let mag = dt / (dsq * dsq.sqrt());
    let mi = s.m[i];
    let mj = s.m[j];
    s.vx[i] -= (dx * mj) * mag;
    s.vy[i] -= (dy * mj) * mag;
    s.vz[i] -= (dz * mj) * mag;
    s.vx[j] += (dx * mi) * mag;
    s.vy[j] += (dy * mi) * mag;
    s.vz[j] += (dz * mi) * mag;
}

#[inline(always)]
fn advance(s: &mut System, dt: f64) {
    pair(s, 0, 1, dt);
    pair(s, 0, 2, dt);
    pair(s, 0, 3, dt);
    pair(s, 0, 4, dt);
    pair(s, 1, 2, dt);
    pair(s, 1, 3, dt);
    pair(s, 1, 4, dt);
    pair(s, 2, 3, dt);
    pair(s, 2, 4, dt);
    pair(s, 3, 4, dt);

    for i in 0..5 {
        s.x[i] += dt * s.vx[i];
        s.y[i] += dt * s.vy[i];
        s.z[i] += dt * s.vz[i];
    }
}

fn main() {
    let n: u64 = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<u64>().ok())
        .unwrap_or(1000);

    let mut sys = solar_system();
    println!("{:.9}", energy(&sys));
    for _ in 0..n {
        advance(&mut sys, 0.01);
    }
    println!("{:.9}", energy(&sys));
}
