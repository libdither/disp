#![forbid(unsafe_code)]

const PI: f64 = 3.141592653589793;
const SOLAR_MASS: f64 = 4.0 * PI * PI;
const DAYS_PER_YEAR: f64 = 365.24;

#[derive(Clone, Copy)]
struct Vec3 {
    x: f64,
    y: f64,
    z: f64,
}

impl Vec3 {
    const fn new(x: f64, y: f64, z: f64) -> Self {
        Self { x, y, z }
    }

    fn sub(self, rhs: Self) -> Self {
        Self::new(self.x - rhs.x, self.y - rhs.y, self.z - rhs.z)
    }

    fn norm_sq(self) -> f64 {
        self.x * self.x + self.y * self.y + self.z * self.z
    }

    fn add_scaled(&mut self, dir: Self, s: f64) {
        self.x += dir.x * s;
        self.y += dir.y * s;
        self.z += dir.z * s;
    }

    fn add_scaled2(&mut self, dir: Self, s1: f64, s2: f64) {
        self.x += (dir.x * s1) * s2;
        self.y += (dir.y * s1) * s2;
        self.z += (dir.z * s1) * s2;
    }

    fn sub_scaled2(&mut self, dir: Self, s1: f64, s2: f64) {
        self.x -= (dir.x * s1) * s2;
        self.y -= (dir.y * s1) * s2;
        self.z -= (dir.z * s1) * s2;
    }
}

#[derive(Clone, Copy)]
struct Body {
    pos: Vec3,
    vel: Vec3,
    mass: f64,
}

fn solar_system() -> [Body; 5] {
    [
        Body {
            pos: Vec3::new(0.0, 0.0, 0.0),
            vel: Vec3::new(0.0, 0.0, 0.0),
            mass: SOLAR_MASS,
        },
        Body {
            pos: Vec3::new(
                4.84143144246472090e+00,
                -1.16032004402742839e+00,
                -1.03622044471123109e-01,
            ),
            vel: Vec3::new(
                1.66007664274403694e-03 * DAYS_PER_YEAR,
                7.69901118419740425e-03 * DAYS_PER_YEAR,
                -6.90460016972063023e-05 * DAYS_PER_YEAR,
            ),
            mass: 9.54791938424326609e-04 * SOLAR_MASS,
        },
        Body {
            pos: Vec3::new(
                8.34336671824457987e+00,
                4.12479856412430479e+00,
                -4.03523417114321381e-01,
            ),
            vel: Vec3::new(
                -2.76742510726862411e-03 * DAYS_PER_YEAR,
                4.99852801234917238e-03 * DAYS_PER_YEAR,
                2.30417297573763929e-05 * DAYS_PER_YEAR,
            ),
            mass: 2.85885980666130812e-04 * SOLAR_MASS,
        },
        Body {
            pos: Vec3::new(
                1.28943695621391310e+01,
                -1.51111514016986312e+01,
                -2.23307578892655734e-01,
            ),
            vel: Vec3::new(
                2.96460137564761618e-03 * DAYS_PER_YEAR,
                2.37847173959480950e-03 * DAYS_PER_YEAR,
                -2.96589568540237556e-05 * DAYS_PER_YEAR,
            ),
            mass: 4.36624404335156298e-05 * SOLAR_MASS,
        },
        Body {
            pos: Vec3::new(
                1.53796971148509165e+01,
                -2.59193146099879641e+01,
                1.79258772950371181e-01,
            ),
            vel: Vec3::new(
                2.68067772490389322e-03 * DAYS_PER_YEAR,
                1.62824170038242295e-03 * DAYS_PER_YEAR,
                -9.51592254519715870e-05 * DAYS_PER_YEAR,
            ),
            mass: 5.15138902046611451e-05 * SOLAR_MASS,
        },
    ]
}

fn offset_momentum(bodies: &mut [Body; 5]) {
    let mut p = Vec3::new(0.0, 0.0, 0.0);
    for b in bodies.iter() {
        p.add_scaled(b.vel, b.mass);
    }
    bodies[0].vel = Vec3::new(-p.x / SOLAR_MASS, -p.y / SOLAR_MASS, -p.z / SOLAR_MASS);
}

fn energy(bodies: &[Body; 5]) -> f64 {
    let mut e = 0.0;
    for (i, bi) in bodies.iter().enumerate() {
        e += 0.5 * bi.mass * bi.vel.norm_sq();
        for bj in &bodies[(i + 1)..] {
            let d = bi.pos.sub(bj.pos);
            e -= (bi.mass * bj.mass) / d.norm_sq().sqrt();
        }
    }
    e
}

fn advance(bodies: &mut [Body; 5], dt: f64) {
    let mut rest = bodies.as_mut_slice();
    while let Some((bi, tail)) = rest.split_first_mut() {
        for bj in tail.iter_mut() {
            let d = bi.pos.sub(bj.pos);
            let dsq = d.norm_sq();
            let mag = dt / (dsq * dsq.sqrt());
            bi.vel.sub_scaled2(d, bj.mass, mag);
            bj.vel.add_scaled2(d, bi.mass, mag);
        }
        rest = tail;
    }
    for b in bodies.iter_mut() {
        b.pos.x += dt * b.vel.x;
        b.pos.y += dt * b.vel.y;
        b.pos.z += dt * b.vel.z;
    }
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(1000);

    let mut bodies = solar_system();
    offset_momentum(&mut bodies);
    println!("{:.9}", energy(&bodies));
    for _ in 0..n {
        advance(&mut bodies, 0.01);
    }
    println!("{:.9}", energy(&bodies));
}
