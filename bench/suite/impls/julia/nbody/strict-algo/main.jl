const NB_PI = 3.141592653589793
const SOLAR_MASS = 4.0 * NB_PI * NB_PI
const DAYS_PER_YEAR = 365.24
const DT = 0.01

function init_state()::Vector{Float64}
    s = zeros(Float64, 35)
    # Sun (1..7)
    s[7] = SOLAR_MASS
    # Jupiter (8..14)
    s[8]  =  4.84143144246472090e+00
    s[9]  = -1.16032004402742839e+00
    s[10] = -1.03622044471123109e-01
    s[11] =  1.66007664274403694e-03 * DAYS_PER_YEAR
    s[12] =  7.69901118419740425e-03 * DAYS_PER_YEAR
    s[13] = -6.90460016972063023e-05 * DAYS_PER_YEAR
    s[14] =  9.54791938424326609e-04 * SOLAR_MASS
    # Saturn (15..21)
    s[15] =  8.34336671824457987e+00
    s[16] =  4.12479856412430479e+00
    s[17] = -4.03523417114321381e-01
    s[18] = -2.76742510726862411e-03 * DAYS_PER_YEAR
    s[19] =  4.99852801234917238e-03 * DAYS_PER_YEAR
    s[20] =  2.30417297573763929e-05 * DAYS_PER_YEAR
    s[21] =  2.85885980666130812e-04 * SOLAR_MASS
    # Uranus (22..28)
    s[22] =  1.28943695621391310e+01
    s[23] = -1.51111514016986312e+01
    s[24] = -2.23307578892655734e-01
    s[25] =  2.96460137564761618e-03 * DAYS_PER_YEAR
    s[26] =  2.37847173959480950e-03 * DAYS_PER_YEAR
    s[27] = -2.96589568540237556e-05 * DAYS_PER_YEAR
    s[28] =  4.36624404335156298e-05 * SOLAR_MASS
    # Neptune (29..35)
    s[29] =  1.53796971148509165e+01
    s[30] = -2.59193146099879641e+01
    s[31] =  1.79258772950371181e-01
    s[32] =  2.68067772490389322e-03 * DAYS_PER_YEAR
    s[33] =  1.62824170038242295e-03 * DAYS_PER_YEAR
    s[34] = -9.51592254519715870e-05 * DAYS_PER_YEAR
    s[35] =  5.15138902046611451e-05 * SOLAR_MASS

    px = 0.0
    py = 0.0
    pz = 0.0
    for i in 8:7:29
        m = s[i + 6]
        px += s[i + 3] * m
        py += s[i + 4] * m
        pz += s[i + 5] * m
    end
    s[4] = -px / SOLAR_MASS
    s[5] = -py / SOLAR_MASS
    s[6] = -pz / SOLAR_MASS
    return s
end

function energy(s::Vector{Float64})::Float64
    e = 0.0
    for i in 1:7:29
        vx = s[i + 3]
        vy = s[i + 4]
        vz = s[i + 5]
        mi = s[i + 6]
        e += 0.5 * mi * (vx * vx + vy * vy + vz * vz)
        for j in (i + 7):7:29
            dx = s[i] - s[j]
            dy = s[i + 1] - s[j + 1]
            dz = s[i + 2] - s[j + 2]
            dist = sqrt(dx * dx + dy * dy + dz * dz)
            e -= (mi * s[j + 6]) / dist
        end
    end
    return e
end

function advance!(s::Vector{Float64}, steps::Int)
    for _ in 1:steps
        for i in 1:7:22
            xi = s[i]
            yi = s[i + 1]
            zi = s[i + 2]
            mi = s[i + 6]
            for j in (i + 7):7:29
                dx = xi - s[j]
                dy = yi - s[j + 1]
                dz = zi - s[j + 2]
                d2 = dx * dx + dy * dy + dz * dz
                mag = DT / (d2 * sqrt(d2))
                mj = s[j + 6]
                s[i + 3] -= (dx * mj) * mag
                s[i + 4] -= (dy * mj) * mag
                s[i + 5] -= (dz * mj) * mag
                s[j + 3] += (dx * mi) * mag
                s[j + 4] += (dy * mi) * mag
                s[j + 5] += (dz * mi) * mag
            end
        end
        for i in 1:7:29
            s[i]     += DT * s[i + 3]
            s[i + 1] += DT * s[i + 4]
            s[i + 2] += DT * s[i + 5]
        end
    end
end

function solve(steps::Int)::String
    s = init_state()
    e0 = energy(s)
    advance!(s, steps)
    e1 = energy(s)
    return Base.Ryu.writefixed(e0, 9) * "\n" * Base.Ryu.writefixed(e1, 9) * "\n"
end

function run_main()
    s_arg = length(ARGS) >= 1 ? strip(ARGS[1]) : ""
    n = isempty(s_arg) ? 1000 : parse(Int, s_arg)
    raw_iters = get(ENV, "BENCH_ITERS", "")
    iters = something(tryparse(Int, raw_iters), 0)
    if iters > 0
        out = ""
        for _ in 1:iters
            t0 = time_ns()
            out = solve(n)
            dt = time_ns() - t0
            println(stderr, "ITER_NS ", dt)
        end
        write(stdout, out)
    else
        write(stdout, solve(n))
    end
end

run_main()
