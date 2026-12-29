local char = string.char
local concat = table.concat

local POW2 = { 1, 2, 4, 8, 16, 32, 64, 128 }
local BYTES = {}
for i = 0, 255 do
  BYTES[i] = char(i)
end

local function solve(n)
  local inv_n = 2.0 / n
  local cr_table = {}
  for x = 0, n - 1 do
    cr_table[x + 1] = x * inv_n - 1.5
  end

  local out = { string.format("P4\n%d %d\n", n, n) }
  local row = {}
  for y = 0, n - 1 do
    local ci = y * inv_n - 1.0
    local byte_acc = 0
    local bit_num = 0
    local rlen = 0
    for x = 1, n do
      local cr = cr_table[x]
      local zr = cr
      local zi = ci
      local bit = 1
      for _ = 1, 49 do
        local tr = zr * zr
        local ti = zi * zi
        if tr + ti > 4.0 then
          bit = 0
          break
        end
        zi = (zr + zr) * zi + ci
        zr = tr - ti + cr
      end
      if bit == 1 and (zr * zr + zi * zi > 4.0) then
        bit = 0
      end
      byte_acc = byte_acc * 2 + bit
      bit_num = bit_num + 1
      if bit_num == 8 then
        rlen = rlen + 1
        row[rlen] = BYTES[byte_acc]
        byte_acc = 0
        bit_num = 0
      end
    end
    if bit_num > 0 then
      rlen = rlen + 1
      row[rlen] = BYTES[byte_acc * POW2[9 - bit_num]]
    end
    out[#out + 1] = concat(row, "", 1, rlen)
  end
  return concat(out)
end

local raw = arg and arg[1]
local n = (raw and raw ~= "") and math.floor(tonumber(raw)) or 200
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
