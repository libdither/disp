local find = string.find
local gsub = string.gsub
local sub = string.sub
local lower = string.lower
local format = string.format
local concat = table.concat

local VARIANTS = {
  { "agggtaaa|tttaccct", "agggtaaa", "tttaccct" },
  { "[cgt]gggtaaa|tttaccc[acg]", "[cgt]gggtaaa", "tttaccc[acg]" },
  { "a[act]ggtaaa|tttacc[agt]t", "a[act]ggtaaa", "tttacc[agt]t" },
  { "ag[act]gtaaa|tttac[agt]ct", "ag[act]gtaaa", "tttac[agt]ct" },
  { "agg[act]taaa|ttta[agt]cct", "agg[act]taaa", "ttta[agt]cct" },
  { "aggg[acg]aaa|ttt[cgt]ccct", "aggg[acg]aaa", "ttt[cgt]ccct" },
  { "agggt[cgt]aa|tt[acg]accct", "agggt[cgt]aa", "tt[acg]accct" },
  { "agggta[cgt]a|t[acg]taccct", "agggta[cgt]a", "t[acg]taccct" },
  { "agggtaa[cgt]|[acg]ttaccct", "agggtaa[cgt]", "[acg]ttaccct" },
}

local function count_alt(s, p1, p2)
  local cnt = 0
  local i1, e1 = find(s, p1, 1)
  local i2, e2 = find(s, p2, 1)
  while i1 or i2 do
    cnt = cnt + 1
    local next_pos
    if i1 and (not i2 or i1 <= i2) then
      next_pos = e1 + 1
    else
      next_pos = e2 + 1
    end
    if i1 and i1 < next_pos then
      i1, e1 = find(s, p1, next_pos)
    end
    if i2 and i2 < next_pos then
      i2, e2 = find(s, p2, next_pos)
    end
  end
  return cnt
end

local function sub_alt(s, pats, rep)
  local np = #pats
  local starts = {}
  local ends = {}
  for k = 1, np do
    starts[k], ends[k] = find(s, pats[k], 1)
  end
  local parts = {}
  local pos = 1
  while true do
    local best_i = nil
    local best_e = nil
    for k = 1, np do
      local sk = starts[k]
      if sk and (not best_i or sk < best_i) then
        best_i = sk
        best_e = ends[k]
      end
    end
    if not best_i then
      break
    end
    parts[#parts + 1] = sub(s, pos, best_i - 1)
    parts[#parts + 1] = rep
    pos = best_e + 1
    for k = 1, np do
      local sk = starts[k]
      if sk and sk < pos then
        starts[k], ends[k] = find(s, pats[k], pos)
      end
    end
  end
  parts[#parts + 1] = sub(s, pos)
  return concat(parts)
end

local SUB2_PATS = { "aND", "caN", "Ha[DS]", "WaS" }
local SUB3_PATS = { "a[NSt]", "BY" }

local function solve(text)
  local ilen = #text
  local seq = gsub(text, ">[^\n]*\n", "")
  seq = gsub(seq, "\n", "")
  local clen = #seq

  local low = lower(seq)
  local out = {}
  for i = 1, #VARIANTS do
    local v = VARIANTS[i]
    local cnt = count_alt(low, v[2], v[3])
    out[#out + 1] = format("%s %d\n", v[1], cnt)
  end

  local s = gsub(seq, "tHa[Nt]", "<4>")
  s = sub_alt(s, SUB2_PATS, "<3>")
  s = sub_alt(s, SUB3_PATS, "<2>")
  s = gsub(s, "<[^>]*>", "|")
  s = gsub(s, "|[^|]+|", "-")

  out[#out + 1] = format("\n%d\n%d\n%d\n", ilen, clen, #s)
  return concat(out)
end

local text = io.stdin:read("*a") or ""
local raw_iters = os.getenv("BENCH_ITERS")
local iters = raw_iters and tonumber(raw_iters) or 0
if iters and iters > 0 then
  local out = ""
  for _ = 1, iters do
    local t0 = os.clock()
    out = solve(text)
    local dt = math.floor((os.clock() - t0) * 1e9)
    io.stderr:write(format("ITER_NS %d\n", dt))
  end
  io.stdout:write(out)
else
  io.stdout:write(solve(text))
end
