local floor = math.floor
local format = string.format

local U32 = 4294967296

local LEAF_SALT_HI = 2654435769   -- 0x9e3779b9
local LEAF_SALT_LO = 2135587861   -- 0x7f4a7c15
local NODE_SALT_HI = 3518319154   -- 0xd1b54a32
local NODE_SALT_LO = 3516067075   -- 0xd192ed03

local M1_HI0 = 18285   -- 0x476d
local M1_HI1 = 48984   -- 0xbf58
local M1_LO0 = 58809   -- 0xe5b9
local M1_LO1 = 7396    -- 0x1ce4

local M2_HI0 = 18875   -- 0x49bb
local M2_HI1 = 38096   -- 0x94d0
local M2_LO0 = 4587    -- 0x11eb
local M2_LO1 = 4913    -- 0x1331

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

local function mix64(hi, lo)
  -- x ^= x >> 30
  local r30Lo = floor(lo / 1073741824) + (hi % 1073741824) * 4
  local r30Hi = floor(hi / 1073741824)
  lo = bxor32(lo, r30Lo)
  hi = bxor32(hi, r30Hi)

  -- x *= M1
  local x0 = lo % 65536
  local x1 = floor(lo / 65536)
  local p00 = x0 * M1_LO0
  local p01 = x0 * M1_LO1
  local p10 = x1 * M1_LO0
  local p11 = x1 * M1_LO1
  local mid = floor(p00 / 65536) + (p01 % 65536) + (p10 % 65536)
  local nLo = (p00 % 65536) + (mid % 65536) * 65536
  local xh0 = hi % 65536
  local xh1 = floor(hi / 65536)
  local c1 = xh0 * M1_LO0 + ((xh0 * M1_LO1 + xh1 * M1_LO0) % 65536) * 65536
  local c2 = x0 * M1_HI0 + ((x0 * M1_HI1 + x1 * M1_HI0) % 65536) * 65536
  local nHi = (p11 + floor(p01 / 65536) + floor(p10 / 65536) + floor(mid / 65536) + c1 + c2) % U32

  -- x ^= x >> 27
  local r27Lo = floor(nLo / 134217728) + (nHi % 134217728) * 32
  local r27Hi = floor(nHi / 134217728)
  lo = bxor32(nLo, r27Lo)
  hi = bxor32(nHi, r27Hi)

  -- x *= M2
  x0 = lo % 65536
  x1 = floor(lo / 65536)
  p00 = x0 * M2_LO0
  p01 = x0 * M2_LO1
  p10 = x1 * M2_LO0
  p11 = x1 * M2_LO1
  mid = floor(p00 / 65536) + (p01 % 65536) + (p10 % 65536)
  nLo = (p00 % 65536) + (mid % 65536) * 65536
  xh0 = hi % 65536
  xh1 = floor(hi / 65536)
  c1 = xh0 * M2_LO0 + ((xh0 * M2_LO1 + xh1 * M2_LO0) % 65536) * 65536
  c2 = x0 * M2_HI0 + ((x0 * M2_HI1 + x1 * M2_HI0) % 65536) * 65536
  nHi = (p11 + floor(p01 / 65536) + floor(p10 / 65536) + floor(mid / 65536) + c1 + c2) % U32

  -- x ^= x >> 31
  local r31Lo = floor(nLo / 2147483648) + (nHi % 2147483648) * 2
  local r31Hi = floor(nHi / 2147483648)
  return bxor32(nHi, r31Hi), bxor32(nLo, r31Lo)
end

local function node_hash(lHi, lLo, rHi, rLo)
  local rotLo = (rLo % 32768) * 131072 + floor(rHi / 32768)
  local rotHi = (rHi % 32768) * 131072 + floor(rLo / 32768)
  return mix64(bxor32(bxor32(lHi, rotHi), NODE_SALT_HI), bxor32(bxor32(lLo, rotLo), NODE_SALT_LO))
end

local function build_tree(depth, idxHi, idxLo)
  if depth == 0 then
    local hHi, hLo = mix64(bxor32(idxHi, LEAF_SALT_HI), bxor32(idxLo, LEAF_SALT_LO))
    return { hHi, hLo, nil, nil }
  end
  local nextHi = (idxHi % 2147483648) * 2 + floor(idxLo / 2147483648)
  local leftLo = (idxLo % 2147483648) * 2
  local left = build_tree(depth - 1, nextHi, leftLo)
  local right = build_tree(depth - 1, nextHi, leftLo + 1)
  local hHi, hLo = node_hash(left[1], left[2], right[1], right[2])
  return { hHi, hLo, left, right }
end

local function verify_tree(node)
  local l = node[3]
  local r = node[4]
  if l == nil or r == nil then
    return 1
  end
  local lc = verify_tree(l)
  local rc = verify_tree(r)
  if lc == 0 or rc == 0 then
    return 0
  end
  local hHi, hLo = node_hash(l[1], l[2], r[1], r[2])
  if node[1] ~= hHi or node[2] ~= hLo then
    return 0
  end
  return 1 + lc + rc
end

local function solve(depth)
  local root = build_tree(depth, 0, 0)
  local verified = verify_tree(root)
  return format("%08x%08x %d\n", root[1], root[2], verified)
end

local raw = arg and arg[1]
local depth = (raw and raw ~= "") and floor(tonumber(raw)) or 10
local raw_iters = os.getenv("BENCH_ITERS")
local iters = raw_iters and tonumber(raw_iters) or 0
if iters and iters > 0 then
  local out = ""
  for _ = 1, iters do
    local t0 = os.clock()
    out = solve(depth)
    local dt = floor((os.clock() - t0) * 1e9)
    io.stderr:write(format("ITER_NS %d\n", dt))
  end
  io.stdout:write(out)
else
  io.stdout:write(solve(depth))
end
