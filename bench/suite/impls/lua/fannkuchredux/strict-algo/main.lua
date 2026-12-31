local floor = math.floor

local function solve(n)
  if n <= 1 then
    return string.format("0\nPfannkuchen(%d) = 0\n", n)
  end
  local perm = {}
  local perm1 = {}
  local count = {}
  for i = 1, n do
    perm1[i] = i - 1
    perm[i] = 0
    count[i] = 0
  end

  local max_flips = 0
  local checksum = 0
  local perm_count = 0
  local r = n

  while true do
    while r ~= 1 do
      count[r] = r
      r = r - 1
    end
    for i = 1, n do
      perm[i] = perm1[i]
    end

    local flips = 0
    local k = perm[1]
    while k ~= 0 do
      local k2 = floor((k + 1) / 2)
      for i = 1, k2 do
        local j = k + 2 - i
        local tmp = perm[i]
        perm[i] = perm[j]
        perm[j] = tmp
      end
      flips = flips + 1
      k = perm[1]
    end

    if flips > max_flips then
      max_flips = flips
    end
    if perm_count % 2 == 0 then
      checksum = checksum + flips
    else
      checksum = checksum - flips
    end
    perm_count = perm_count + 1

    while true do
      if r == n then
        return string.format("%d\nPfannkuchen(%d) = %d\n", checksum, n, max_flips)
      end
      local perm0 = perm1[1]
      for i = 1, r do
        perm1[i] = perm1[i + 1]
      end
      perm1[r + 1] = perm0
      local c = count[r + 1] - 1
      count[r + 1] = c
      if c > 0 then
        break
      end
      r = r + 1
    end
  end
end

local raw = arg and arg[1]
local n = (raw and raw ~= "") and floor(tonumber(raw)) or 7
local raw_iters = os.getenv("BENCH_ITERS")
local iters = raw_iters and tonumber(raw_iters) or 0
if iters and iters > 0 then
  local out = ""
  for _ = 1, iters do
    local t0 = os.clock()
    out = solve(n)
    local dt = floor((os.clock() - t0) * 1e9)
    io.stderr:write(string.format("ITER_NS %d\n", dt))
  end
  io.stdout:write(out)
else
  io.stdout:write(solve(n))
end
