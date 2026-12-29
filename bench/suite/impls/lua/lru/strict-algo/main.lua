local floor = math.floor
local format = string.format

local U32 = 4294967296
local CAP = 256
local KEY_SPACE = 512

local LCG_A_HI = 1481765933   -- 0x5851f42d
local LCG_A_HI0 = 62509       -- 0xf42d
local LCG_A_HI1 = 22609       -- 0x5851
local LCG_A_LO0 = 32557       -- 0x7f2d
local LCG_A_LO1 = 19605       -- 0x4c95
local LCG_C_HI = 335903614    -- 0x14057b7e
local LCG_C_LO = 4150755663   -- 0xf767814f

local XOR4 = {
  0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,
  1,0,3,2,5,4,7,6,9,8,11,10,13,12,15,14,
  2,3,0,1,6,7,4,5,10,11,8,9,14,15,12,13,
  3,2,1,0,7,6,5,4,11,10,9,8,15,14,13,12,
  4,5,6,7,0,1,2,3,12,13,14,15,8,9,10,11,
  5,4,7,6,1,0,3,2,13,12,15,14,9,8,11,10,
  6,7,4,5,2,3,0,1,14,15,12,13,10,11,8,9,
  7,6,5,4,3,2,1,0,15,14,13,12,11,10,9,8,
  8,9,10,11,12,13,14,15,0,1,2,3,4,5,6,7,
  9,8,11,10,13,12,15,14,1,0,3,2,5,4,7,6,
  10,11,8,9,14,15,12,13,2,3,0,1,6,7,4,5,
  11,10,9,8,15,14,13,12,3,2,1,0,7,6,5,4,
  12,13,14,15,8,9,10,11,4,5,6,7,0,1,2,3,
  13,12,15,14,9,8,11,10,5,4,7,6,1,0,3,2,
  14,15,12,13,10,11,8,9,6,7,4,5,2,3,0,1,
  15,14,13,12,11,10,9,8,7,6,5,4,3,2,1,0,
}

local XOR8 = {}
for a = 0, 255 do
  local a0 = a % 16
  local a1 = floor(a / 16)
  local base = a * 256
  for b = 0, 255 do
    local b0 = b % 16
    local b1 = floor(b / 16)
    XOR8[base + b + 1] = XOR4[a0 * 16 + b0 + 1] + XOR4[a1 * 16 + b1 + 1] * 16
  end
end

local function bxor32(a, b)
  local a0 = a % 256
  local r1 = floor(a / 256)
  local a1 = r1 % 256
  local r2 = floor(r1 / 256)
  local a2 = r2 % 256
  local a3 = floor(r2 / 256)
  local b0 = b % 256
  local q1 = floor(b / 256)
  local b1 = q1 % 256
  local q2 = floor(q1 / 256)
  local b2 = q2 % 256
  local b3 = floor(q2 / 256)
  return XOR8[a0 * 256 + b0 + 1]
    + XOR8[a1 * 256 + b1 + 1] * 256
    + XOR8[a2 * 256 + b2 + 1] * 65536
    + XOR8[a3 * 256 + b3 + 1] * 16777216
end

local function solve(n)
  local prev = {}
  local next_arr = {}
  local vals = {}
  local present = {}
  for i = 1, KEY_SPACE do
    prev[i] = 0
    next_arr[i] = 0
    vals[i] = 0
    present[i] = 0
  end

  local head = 0
  local tail = 0
  local size = 0

  local sHi = 305419896    -- 0x12345678
  local sLo = 2596069104   -- 0x9abcdef0
  local cHi = 3421674724   -- 0xcbf29ce4
  local cLo = 2216829733   -- 0x84222325

  local hits = 0
  local misses = 0
  local evictions = 0

  for step = 0, n - 1 do
    -- state = (state * LCG_A + LCG_C) mod 2^64
    local s0 = sLo % 65536
    local s1 = floor(sLo / 65536)
    local p00 = s0 * LCG_A_LO0
    local p01 = s0 * LCG_A_LO1
    local p10 = s1 * LCG_A_LO0
    local p11 = s1 * LCG_A_LO1
    local mid = floor(p00 / 65536) + (p01 % 65536) + (p10 % 65536)
    local mulLo = (p00 % 65536) + (mid % 65536) * 65536

    local sh0 = sHi % 65536
    local sh1 = floor(sHi / 65536)
    local c1 = sh0 * LCG_A_LO0 + ((sh0 * LCG_A_LO1 + sh1 * LCG_A_LO0) % 65536) * 65536
    local c2 = s0 * LCG_A_HI0 + ((s0 * LCG_A_HI1 + s1 * LCG_A_HI0) % 65536) * 65536
    local mulHi = (p11 + floor(p01 / 65536) + floor(p10 / 65536) + floor(mid / 65536) + c1 + c2) % U32

    local sumLo = mulLo + LCG_C_LO
    local carry = 0
    if sumLo >= U32 then
      sLo = sumLo - U32
      carry = 1
    else
      sLo = sumLo
    end
    sHi = (mulHi + LCG_C_HI + carry) % U32

    local op = sHi % 10
    local key0 = floor(sLo / 65536) % 512
    local idx = key0 + 1

    if op < 6 then
      if present[idx] ~= 0 then
        if idx ~= head then
          local p = prev[idx]
          local nx = next_arr[idx]
          if p ~= 0 then
            next_arr[p] = nx
          end
          if nx ~= 0 then
            prev[nx] = p
          else
            tail = p
          end
          prev[idx] = 0
          next_arr[idx] = head
          if head ~= 0 then
            prev[head] = idx
          end
          head = idx
        end
        hits = hits + 1
        cLo = bxor32(cLo, vals[idx])
      else
        misses = misses + 1
        cLo = bxor32(cLo, key0 + 1)
      end
      -- checksum *= FNV_PRIME (0x00000100000001B3)
      local fp00 = (cLo % 65536) * 435
      local fmid = floor(fp00 / 65536) + floor(cLo / 65536) * 435
      local nextCHi = (floor(fmid / 65536) + cHi * 435 + (cLo % 16777216) * 256) % U32
      cLo = (fp00 % 65536) + (fmid % 65536) * 65536
      cHi = nextCHi
    else
      local shifted = (sHi % 256) * 16777216 + floor(sLo / 256)
      local val = bxor32(shifted, step % U32)
      if present[idx] ~= 0 then
        vals[idx] = val
        if idx ~= head then
          local p = prev[idx]
          local nx = next_arr[idx]
          if p ~= 0 then
            next_arr[p] = nx
          end
          if nx ~= 0 then
            prev[nx] = p
          else
            tail = p
          end
          prev[idx] = 0
          next_arr[idx] = head
          if head ~= 0 then
            prev[head] = idx
          end
          head = idx
        end
      else
        if size == CAP then
          local old = tail
          present[old] = 0
          local p = prev[old]
          tail = p
          if p ~= 0 then
            next_arr[p] = 0
          else
            head = 0
          end
          prev[old] = 0
          next_arr[old] = 0
          size = size - 1
          evictions = evictions + 1
        end
        present[idx] = 1
        vals[idx] = val
        prev[idx] = 0
        next_arr[idx] = head
        if head ~= 0 then
          prev[head] = idx
        else
          tail = idx
        end
        head = idx
        size = size + 1
      end
    end
  end

  local cur = head
  while cur ~= 0 do
    cHi = bxor32(cHi, cur - 1)
    cLo = bxor32(cLo, vals[cur])
    local fp00 = (cLo % 65536) * 435
    local fmid = floor(fp00 / 65536) + floor(cLo / 65536) * 435
    local nextCHi = (floor(fmid / 65536) + cHi * 435 + (cLo % 16777216) * 256) % U32
    cLo = (fp00 % 65536) + (fmid % 65536) * 65536
    cHi = nextCHi
    cur = next_arr[cur]
  end

  return format("%d %d %d %d %08x%08x\n", hits, misses, evictions, size, cHi, cLo)
end

local raw = arg and arg[1]
local n = (raw and raw ~= "") and floor(tonumber(raw)) or 2000
local raw_iters = os.getenv("BENCH_ITERS")
local iters = raw_iters and tonumber(raw_iters) or 0
if iters and iters > 0 then
  local out = ""
  for _ = 1, iters do
    local t0 = os.clock()
    out = solve(n)
    local dt = floor((os.clock() - t0) * 1e9)
    io.stderr:write(format("ITER_NS %d\n", dt))
  end
  io.stdout:write(out)
else
  io.stdout:write(solve(n))
end
