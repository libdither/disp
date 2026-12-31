local function mul_av(u, out, n)
  for i = 1, n do
    local s = 0.0
    local i0 = i - 1
    for j = 1, n do
      local ij = i0 + (j - 1)
      s = s + (1.0 / (ij * (ij + 1) * 0.5 + i)) * u[j]
    end
    out[i] = s
  end
end

local function mul_atv(u, out, n)
  for i = 1, n do
    local s = 0.0
    local i0 = i - 1
    for j = 1, n do
      local ij = i0 + (j - 1)
      s = s + (1.0 / (ij * (ij + 1) * 0.5 + j)) * u[j]
    end
    out[i] = s
  end
end

local function mul_atav(u, out, tmp, n)
  mul_av(u, tmp, n)
  mul_atv(tmp, out, n)
end

local function solve(n)
  local u = {}
  local v = {}
  local tmp = {}
  for i = 1, n do
    u[i] = 1.0
    v[i] = 0.0
    tmp[i] = 0.0
  end
  for _ = 1, 10 do
    mul_atav(u, v, tmp, n)
    mul_atav(v, u, tmp, n)
  end
  local vBv = 0.0
  local vv = 0.0
  for i = 1, n do
    local vi = v[i]
    vBv = vBv + u[i] * vi
    vv = vv + vi * vi
  end
  return string.format("%.9f\n", math.sqrt(vBv / vv))
end

local raw = arg and arg[1]
local n = (raw and raw ~= "") and math.floor(tonumber(raw)) or 100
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
