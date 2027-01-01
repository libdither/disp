use std::simd::Simd;

const PI: f64 = 3.141592653589793;
const SOLAR_MASS: f64 = 4.0 * PI * PI;
const DAYS_PER_YEAR: f64 = 365.24;

#[derive(Clone, Copy)]
struct Body {
    x: f64,
    y: f64,
    z: f64,
    vx: f64,
    vy: f64,
    vz: f64,
    mass: f64,
}

fn solar_system() -> [Body; 5] {
    [
        Body {
            x: 0.0,
            y: 0.0,
            z: 0.0,
            vx: 0.0,
            vy: 0.0,
            vz: 0.0,
            mass: SOLAR_MASS,
        },
        Body {
            x: 4.84143144246472090e+00,
            y: -1.16032004402742839e+00,
            z: -1.03622044471123109e-01,
            vx: 1.66007664274403694e-03 * DAYS_PER_YEAR,
            vy: 7.69901118419740425e-03 * DAYS_PER_YEAR,
            vz: -6.90460016972063023e-05 * DAYS_PER_YEAR,
            mass: 9.54791938424326609e-04 * SOLAR_MASS,
        },
        Body {
            x: 8.34336671824457987e+00,
            y: 4.12479856412430479e+00,
            z: -4.03523417114321381e-01,
            vx: -2.76742510726862411e-03 * DAYS_PER_YEAR,
            vy: 4.99852801234917238e-03 * DAYS_PER_YEAR,
            vz: 2.30417297573763929e-05 * DAYS_PER_YEAR,
            mass: 2.85885980666130812e-04 * SOLAR_MASS,
        },
        Body {
            x: 1.28943695621391310e+01,
            y: -1.51111514016986312e+01,
            z: -2.23307578892655734e-01,
            vx: 2.96460137564761618e-03 * DAYS_PER_YEAR,
            vy: 2.37847173959480950e-03 * DAYS_PER_YEAR,
            vz: -2.96589568540237556e-05 * DAYS_PER_YEAR,
            mass: 4.36624404335156298e-05 * SOLAR_MASS,
        },
        Body {
            x: 1.53796971148509165e+01,
            y: -2.59193146099879641e+01,
            z: 1.79258772950371181e-01,
            vx: 2.68067772490389322e-03 * DAYS_PER_YEAR,
            vy: 1.62824170038242295e-03 * DAYS_PER_YEAR,
            vz: -9.51592254519715870e-05 * DAYS_PER_YEAR,
            mass: 5.15138902046611451e-05 * SOLAR_MASS,
        },
    ]
}

fn offset_momentum(bodies: &mut [Body; 5]) {
    let mut px = 0.0;
    let mut py = 0.0;
    let mut pz = 0.0;
    for b in bodies.iter() {
        px += b.vx * b.mass;
        py += b.vy * b.mass;
        pz += b.vz * b.mass;
    }
    bodies[0].vx = -px / SOLAR_MASS;
    bodies[0].vy = -py / SOLAR_MASS;
    bodies[0].vz = -pz / SOLAR_MASS;
}

fn energy(bodies: &[Body; 5]) -> f64 {
    let mut e = 0.0;
    for i in 0..5 {
        let bi = bodies[i];
        e += 0.5 * bi.mass * (bi.vx * bi.vx + bi.vy * bi.vy + bi.vz * bi.vz);
        for j in (i + 1)..5 {
            let bj = bodies[j];
            let dx = bi.x - bj.x;
            let dy = bi.y - bj.y;
            let dz = bi.z - bj.z;
            let dist = (dx * dx + dy * dy + dz * dz).sqrt();
            e -= (bi.mass * bj.mass) / dist;
        }
    }
    e
}

type Vector = Simd<f64, 4>;

#[inline(always)]
fn kick(pos: &[Vector; 5], vel: &mut [Vector; 5], mass: &[Vector; 5], i: usize, j: usize) {
    let delta = pos[i] - pos[j];
    let sq = (delta * delta).to_array();
    let r = sq[0] + sq[1] + sq[2];
    let mag = Vector::splat(0.01 / (r * r.sqrt()));
    vel[i] = vel[i] - (delta * mass[j]) * mag;
    vel[j] = vel[j] + (delta * mass[i]) * mag;
}

fn simulate(bodies: &mut [Body; 5], n: usize) {
    let mut pos = [Vector::splat(0.0); 5];
    let mut vel = [Vector::splat(0.0); 5];
    let mut mass = [Vector::splat(0.0); 5];
    for i in 0..5 {
        let b = bodies[i];
        pos[i] = Vector::from_array([b.x, b.y, b.z, 0.0]);
        vel[i] = Vector::from_array([b.vx, b.vy, b.vz, 0.0]);
        mass[i] = Vector::splat(b.mass);
    }
    for _ in 0..n {
        kick(&pos, &mut vel, &mass, 0, 1);
        kick(&pos, &mut vel, &mass, 0, 2);
        kick(&pos, &mut vel, &mass, 0, 3);
        kick(&pos, &mut vel, &mass, 0, 4);
        kick(&pos, &mut vel, &mass, 1, 2);
        kick(&pos, &mut vel, &mass, 1, 3);
        kick(&pos, &mut vel, &mass, 1, 4);
        kick(&pos, &mut vel, &mass, 2, 3);
        kick(&pos, &mut vel, &mass, 2, 4);
        kick(&pos, &mut vel, &mass, 3, 4);

        for i in 0..5 {
            pos[i] = pos[i] + Vector::splat(0.01) * vel[i];
        }
    }
    for i in 0..5 {
        let p = pos[i].to_array();
        let v = vel[i].to_array();
        bodies[i].x = p[0];
        bodies[i].y = p[1];
        bodies[i].z = p[2];
        bodies[i].vx = v[0];
        bodies[i].vy = v[1];
        bodies[i].vz = v[2];
    }
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(1000);

    let mut bodies = solar_system();
    offset_momentum(&mut bodies);
    println!("{:.9}", energy(&bodies));
    simulate(&mut bodies, n);
    println!("{:.9}", energy(&bodies));
}
