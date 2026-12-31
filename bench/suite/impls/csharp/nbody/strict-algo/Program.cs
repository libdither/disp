using System;
using System.Diagnostics;
using System.Globalization;

class Program
{
    const double Pi = 3.141592653589793;
    const double SolarMass = 4.0 * Pi * Pi;
    const double DaysPerYear = 365.24;

    struct Body
    {
        public double X, Y, Z;
        public double Vx, Vy, Vz;
        public double Mass;
    }

    static void OffsetMomentum(Body[] bodies)
    {
        double px = 0.0, py = 0.0, pz = 0.0;
        for (int i = 0; i < 5; i++)
        {
            px += bodies[i].Vx * bodies[i].Mass;
            py += bodies[i].Vy * bodies[i].Mass;
            pz += bodies[i].Vz * bodies[i].Mass;
        }
        bodies[0].Vx = -px / SolarMass;
        bodies[0].Vy = -py / SolarMass;
        bodies[0].Vz = -pz / SolarMass;
    }

    static double Energy(Body[] bodies)
    {
        double e = 0.0;
        for (int i = 0; i < 5; i++)
        {
            ref Body b = ref bodies[i];
            e += 0.5 * b.Mass * (b.Vx * b.Vx + b.Vy * b.Vy + b.Vz * b.Vz);
            for (int j = i + 1; j < 5; j++)
            {
                ref Body b2 = ref bodies[j];
                double dx = b.X - b2.X;
                double dy = b.Y - b2.Y;
                double dz = b.Z - b2.Z;
                double dist = Math.Sqrt(dx * dx + dy * dy + dz * dz);
                e -= (b.Mass * b2.Mass) / dist;
            }
        }
        return e;
    }

    static void Advance(Body[] bodies, double dt)
    {
        for (int i = 0; i < 5; i++)
        {
            ref Body bi = ref bodies[i];
            for (int j = i + 1; j < 5; j++)
            {
                ref Body bj = ref bodies[j];
                double dx = bi.X - bj.X;
                double dy = bi.Y - bj.Y;
                double dz = bi.Z - bj.Z;
                double dSq = dx * dx + dy * dy + dz * dz;
                double dist = Math.Sqrt(dSq);
                double mag = dt / (dSq * dist);

                bi.Vx -= dx * bj.Mass * mag;
                bi.Vy -= dy * bj.Mass * mag;
                bi.Vz -= dz * bj.Mass * mag;

                bj.Vx += dx * bi.Mass * mag;
                bj.Vy += dy * bi.Mass * mag;
                bj.Vz += dz * bi.Mass * mag;
            }
        }
        for (int i = 0; i < 5; i++)
        {
            bodies[i].X += dt * bodies[i].Vx;
            bodies[i].Y += dt * bodies[i].Vy;
            bodies[i].Z += dt * bodies[i].Vz;
        }
    }

    static string Solve(int n)
    {
        Body[] bodies = new Body[]
        {
            new Body { Mass = SolarMass },
            new Body {
                X = 4.84143144246472090e+00,
                Y = -1.16032004402742839e+00,
                Z = -1.03622044471123109e-01,
                Vx = 1.66007664274403694e-03 * DaysPerYear,
                Vy = 7.69901118419740425e-03 * DaysPerYear,
                Vz = -6.90460016972063023e-05 * DaysPerYear,
                Mass = 9.54791938424326609e-04 * SolarMass
            },
            new Body {
                X = 8.34336671824457987e+00,
                Y = 4.12479856412430479e+00,
                Z = -4.03523417114321381e-01,
                Vx = -2.76742510726862411e-03 * DaysPerYear,
                Vy = 4.99852801234917238e-03 * DaysPerYear,
                Vz = 2.30417297573763929e-05 * DaysPerYear,
                Mass = 2.85885980666130812e-04 * SolarMass
            },
            new Body {
                X = 1.28943695621391310e+01,
                Y = -1.51111514016986312e+01,
                Z = -2.23307578892655734e-01,
                Vx = 2.96460137564761618e-03 * DaysPerYear,
                Vy = 2.37847173959480950e-03 * DaysPerYear,
                Vz = -2.96589568540237556e-05 * DaysPerYear,
                Mass = 4.36624404335156298e-05 * SolarMass
            },
            new Body {
                X = 1.53796971148509165e+01,
                Y = -2.59193146099879641e+01,
                Z = 1.79258772950371181e-01,
                Vx = 2.68067772490389322e-03 * DaysPerYear,
                Vy = 1.62824170038242295e-03 * DaysPerYear,
                Vz = -9.51592254519715870e-05 * DaysPerYear,
                Mass = 5.15138902046611451e-05 * SolarMass
            }
        };

        OffsetMomentum(bodies);
        double e0 = Energy(bodies);
        for (int i = 0; i < n; i++)
        {
            Advance(bodies, 0.01);
        }
        double e1 = Energy(bodies);
        return e0.ToString("F9", CultureInfo.InvariantCulture) + "\n"
             + e1.ToString("F9", CultureInfo.InvariantCulture) + "\n";
    }

    static void Main(string[] args)
    {
        int n = 1000;
        if (args.Length > 0 && !string.IsNullOrEmpty(args[0]))
        {
            if (int.TryParse(args[0], NumberStyles.Integer, CultureInfo.InvariantCulture, out int v) && v >= 0)
                n = v;
        }

        int iters = 0;
        string rawIters = Environment.GetEnvironmentVariable("BENCH_ITERS");
        if (!string.IsNullOrEmpty(rawIters) && int.TryParse(rawIters.Trim(), NumberStyles.Integer, CultureInfo.InvariantCulture, out int parsed) && parsed > 0)
            iters = parsed;
        if (iters > 0)
        {
            double nsPerTick = 1e9 / Stopwatch.Frequency;
            string result = "";
            for (int iter = 0; iter < iters; iter++)
            {
                long t0 = Stopwatch.GetTimestamp();
                result = Solve(n);
                long dt = (long)((Stopwatch.GetTimestamp() - t0) * nsPerTick);
                Console.Error.Write("ITER_NS " + dt.ToString(CultureInfo.InvariantCulture) + "\n");
            }
            Console.Write(result);
        }
        else
        {
            Console.Write(Solve(n));
        }
    }
}
