declare const process: {
  argv: string[];
  env: { BENCH_ITERS?: string };
  stdout: { write(data: string | Uint8Array): void };
  stderr: { write(data: string): void };
  hrtime: { bigint(): bigint };
};

function solve(n: number) {
  // Positions, velocities and masses in AU/year units with solar momentum balanced.
  const s = new Float64Array([
    0.0, 0.0, 0.0,
    -0.00038766340719874267, -0.0032753590371765707, 2.3935734080003e-05, 39.47841760435743,
    4.841431442464721, -1.1603200440274284, -0.10362204447112311,
    0.606326392995832, 2.81198684491626, -0.02521836165988763, 0.03769367487038949,
    8.34336671824458, 4.124798564124305, -0.4035234171143214,
    -1.0107743461787924, 1.8256623712304119, 0.008415761376584154, 0.011286326131968767,
    12.894369562139131, -15.111151401698631, -0.22330757889265573,
    1.0827910064415354, 0.8687130181696082, -0.010832637401363636, 0.0017237240570597112,
    15.379697114850917, -25.919314609987964, 0.17925877295037118,
    0.979090732243898, 0.5946989986476762, -0.034755955504078104, 0.0020336868699246304
  ]);
  function energy() {
    let e = 0;
    for (let i = 0; i < 35; i += 7) {
      e += 0.5*s[i+6]*(s[i+3]**2 + s[i+4]**2 + s[i+5]**2);
      for (let j = i+7; j < 35; j += 7) {
        const d2 = (s[i]-s[j])**2 + (s[i+1]-s[j+1])**2 + (s[i+2]-s[j+2])**2;
        e -= s[i+6]*s[j+6]/Math.sqrt(d2);
      }
    }
    return e.toFixed(9) + "\n";
  }
  const before = energy();
  for (let step = 0; step < n; step++) {
    for (let i = 0; i < 35; i += 7) {
      const x = s[i], y = s[i+1], z = s[i+2], mass = s[i+6];
      let vx = s[i+3], vy = s[i+4], vz = s[i+5];
      for (let j = i+7; j < 35; j += 7) {
        const dx = x-s[j], dy = y-s[j+1], dz = z-s[j+2];
        const d2 = dx*dx + dy*dy + dz*dz;
        const mag = 0.01/(d2*Math.sqrt(d2)), other = s[j+6];
        vx -= (dx*other)*mag;
        vy -= (dy*other)*mag;
        vz -= (dz*other)*mag;
        s[j+3] += (dx*mass)*mag;
        s[j+4] += (dy*mass)*mag;
        s[j+5] += (dz*mass)*mag;
      }
      s[i+3] = vx;
      s[i+4] = vy;
      s[i+5] = vz;
      s[i] += 0.01*vx;
      s[i+1] += 0.01*vy;
      s[i+2] += 0.01*vz;
    }
  }
  return before + energy();
}

const input = Number(process.argv[2]?.trim() || 1000);
const runs = Number(process.env.BENCH_ITERS) || 0;
let output, iteration = 0;
do {
  const start = process.hrtime.bigint();
  output = solve(input);
  if (runs) process.stderr.write(`ITER_NS ${process.hrtime.bigint() - start}\n`);
} while (++iteration < runs);
process.stdout.write(output);
