local IM = 139968
local IA = 3877
local IC = 29573
local LINE_LEN = 60

local ALU =
  "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" ..
  "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" ..
  "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" ..
  "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
local ALU_LEN = #ALU
local ALU_EXT = ALU .. string.sub(ALU, 1, LINE_LEN)

local function make_cumulative(entries)
  local chars = {}
  local probs = {}
  local cum = 0.0
  local n = #entries
  for i = 1, n do
    chars[i] = entries[i][1]
    cum = cum + entries[i][2]
    if i == n then
      probs[i] = 2.0
    else
      probs[i] = cum
    end
  end
  return chars, probs
end

local IUB_CHARS, IUB_PROBS = make_cumulative({
  { "a", 0.27 }, { "c", 0.12 }, { "g", 0.12 }, { "t", 0.27 },
  { "B", 0.02 }, { "D", 0.02 }, { "H", 0.02 }, { "K", 0.02 },
  { "M", 0.02 }, { "N", 0.02 }, { "R", 0.02 }, { "S", 0.02 },
  { "V", 0.02 }, { "W", 0.02 }, { "Y", 0.02 },
})

local HOMO_CHARS, HOMO_PROBS = make_cumulative({
  { "a", 0.3029549426680 },
  { "c", 0.1979883004921 },
  { "g", 0.1975473066391 },
  { "t", 0.3015094502008 },
})

local sub = string.sub
local concat = table.concat

local function write_repeat(out, count)
  local a_pos = 1
  local rem = count
  local k = #out
  while rem > 0 do
    local m = rem >= LINE_LEN and LINE_LEN or rem
    k = k + 1
    out[k] = sub(ALU_EXT, a_pos, a_pos + m - 1) .. "\n"
    a_pos = a_pos + m
    if a_pos > ALU_LEN then
      a_pos = a_pos - ALU_LEN
    end
    rem = rem - m
  end
end

local function write_random(out, chars, probs, count, seed)
  local rem = count
  local k = #out
  local line = {}
  while rem > 0 do
    local m = rem >= LINE_LEN and LINE_LEN or rem
    for i = 1, m do
      seed = (seed * IA + IC) % IM
      local r = seed / IM
      local j = 1
      while r >= probs[j] do
        j = j + 1
      end
      line[i] = chars[j]
    end
    line[m + 1] = "\n"
    k = k + 1
    out[k] = concat(line, "", 1, m + 1)
    rem = rem - m
  end
  return seed
end

local function solve(n)
  local out = { ">ONE Homo sapiens alu\n" }
  write_repeat(out, 2 * n)
  out[#out + 1] = ">TWO IUB ambiguity codes\n"
  local seed = write_random(out, IUB_CHARS, IUB_PROBS, 3 * n, 42)
  out[#out + 1] = ">THREE Homo sapiens frequency\n"
  write_random(out, HOMO_CHARS, HOMO_PROBS, 5 * n, seed)
  return concat(out)
end

local raw = arg and arg[1]
local n = (raw and raw ~= "") and math.floor(tonumber(raw)) or 1000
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
