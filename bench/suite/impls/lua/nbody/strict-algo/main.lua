local PI = 3.141592653589793
local SOLAR_MASS = 4.0 * PI * PI
local DAYS_PER_YEAR = 365.24
local DT = 0.01
local sqrt = math.sqrt

local function init_state()
  local s = {
    -- Sun (1..7)
    0.0, 0.0, 0.0, 0.0, 0.0, 0.0, SOLAR_MASS,
    -- Jupiter (8..14)
    4.84143144246472090e+00,
    -1.16032004402742839e+00,
    -1.03622044471123109e-01,
    1.66007664274403694e-03 * DAYS_PER_YEAR,
    7.69901118419740425e-03 * DAYS_PER_YEAR,
    -6.90460016972063023e-05 * DAYS_PER_YEAR,
    9.54791938424326609e-04 * SOLAR_MASS,
    -- Saturn (15..21)
    8.34336671824457987e+00,
    4.12479856412430479e+00,
    -4.03523417114321381e-01,
    -2.76742510726862411e-03 * DAYS_PER_YEAR,
    4.99852801234917238e-03 * DAYS_PER_YEAR,
    2.30417297573763929e-05 * DAYS_PER_YEAR,
    2.85885980666130812e-04 * SOLAR_MASS,
    -- Uranus (22..28)
    1.28943695621391310e+01,
    -1.51111514016986312e+01,
    -2.23307578892655734e-01,
    2.96460137564761618e-03 * DAYS_PER_YEAR,
    2.37847173959480950e-03 * DAYS_PER_YEAR,
    -2.96589568540237556e-05 * DAYS_PER_YEAR,
    4.36624404335156298e-05 * SOLAR_MASS,
    -- Neptune (29..35)
    1.53796971148509165e+01,
    -2.59193146099879641e+01,
    1.79258772950371181e-01,
    2.68067772490389322e-03 * DAYS_PER_YEAR,
    1.62824170038242295e-03 * DAYS_PER_YEAR,
    -9.51592254519715870e-05 * DAYS_PER_YEAR,
    5.15138902046611451e-05 * SOLAR_MASS,
  }
  local px, py, pz = 0.0, 0.0, 0.0
  for i = 8, 29, 7 do
    local m = s[i + 6]
    px = px + s[i + 3] * m
    py = py + s[i + 4] * m
    pz = pz + s[i + 5] * m
  end
  s[4] = -px / SOLAR_MASS
  s[5] = -py / SOLAR_MASS
  s[6] = -pz / SOLAR_MASS
  return s
end

local function energy(s)
  local e = 0.0
  for i = 1, 29, 7 do
    local vx, vy, vz, mi = s[i + 3], s[i + 4], s[i + 5], s[i + 6]
    e = e + 0.5 * mi * (vx * vx + vy * vy + vz * vz)
    for j = i + 7, 29, 7 do
      local dx = s[i] - s[j]
      local dy = s[i + 1] - s[j + 1]
      local dz = s[i + 2] - s[j + 2]
      local dist = sqrt(dx * dx + dy * dy + dz * dz)
      e = e - (mi * s[j + 6]) / dist
    end
  end
  return e
end

local function advance(s, steps)
  for _ = 1, steps do
    for i = 1, 22, 7 do
      local xi, yi, zi, mi = s[i], s[i + 1], s[i + 2], s[i + 6]
      for j = i + 7, 29, 7 do
        local dx = xi - s[j]
        local dy = yi - s[j + 1]
        local dz = zi - s[j + 2]
        local d2 = dx * dx + dy * dy + dz * dz
        local mag = DT / (d2 * sqrt(d2))
        local mj = s[j + 6]
        s[i + 3] = s[i + 3] - (dx * mj) * mag
        s[i + 4] = s[i + 4] - (dy * mj) * mag
        s[i + 5] = s[i + 5] - (dz * mj) * mag
        s[j + 3] = s[j + 3] + (dx * mi) * mag
        s[j + 4] = s[j + 4] + (dy * mi) * mag
        s[j + 5] = s[j + 5] + (dz * mi) * mag
      end
    end
    for i = 1, 29, 7 do
      s[i]     = s[i]     + DT * s[i + 3]
      s[i + 1] = s[i + 1] + DT * s[i + 4]
      s[i + 2] = s[i + 2] + DT * s[i + 5]
    end
  end
end

local function solve(steps)
  local s = init_state()
  local e0 = energy(s)
  advance(s, steps)
  local e1 = energy(s)
  return string.format("%.9f\n%.9f\n", e0, e1)
end

local raw = arg and arg[1]
local parsed = raw and tonumber(raw)
local n = parsed and math.floor(parsed) or 1000
local raw_iters = os.getenv("BENCH_ITERS")
local iters = raw_iters and tonumber(raw_iters) or 0
if iters and iters > 0 then
  local out = ""
  for _ = 1, iters do
    local t0 = os.clock()
    out = solve(n)
    local dt = math.floor((os.clock() - t0) * 1e9)
    io.stderr:write(string.format("ITER_NS %d\n", dt))
  end
  io.stdout:write(out)
else
  io.stdout:write(solve(n))
end
