local byte = string.byte
local find = string.find
local floor = math.floor
local format = string.format
local sort = table.sort
local concat = table.concat

local BASE_MAP = {}
BASE_MAP[65] = 0; BASE_MAP[97] = 0
BASE_MAP[67] = 1; BASE_MAP[99] = 1
BASE_MAP[71] = 2; BASE_MAP[103] = 2
BASE_MAP[84] = 3; BASE_MAP[116] = 3

local BASES = { "A", "C", "G", "T" }
local QUERIES = { "GGT", "GGTA", "GGTATT", "GGTATTTTAATT", "GGTATTTTAATTTATAGT" }

local function pack_pattern(pat)
  local acc = 0
  for i = 1, #pat do
    acc = acc * 4 + BASE_MAP[byte(pat, i)]
  end
  return acc
end

local QUERY_SPECS = {}
for i = 1, #QUERIES do
  local q = QUERIES[i]
  local k = #q
  local mod_k = 1
  for _ = 1, k do
    mod_k = mod_k * 4
  end
  QUERY_SPECS[i] = { str = q, k = k, mod_k = mod_k, code = pack_pattern(q) }
end

local function extract_three(input)
  local len = #input
  local pos = 1
  local start_idx = nil

  while pos <= len do
    local idx = find(input, ">", pos, true)
    if not idx then
      break
    end
    if idx > 1 then
      local prev = byte(input, idx - 1)
      if prev ~= 10 and prev ~= 13 then
        pos = idx + 1
        goto continue
      end
    end
    if idx + 5 <= len and string.sub(input, idx + 1, idx + 5) == "THREE" then
      local eol = find(input, "[\r\n]", idx + 6)
      if eol then
        if byte(input, eol) == 13 and eol < len and byte(input, eol + 1) == 10 then
          start_idx = eol + 2
        else
          start_idx = eol + 1
        end
      else
        start_idx = len + 1
      end
      break
    end
    pos = idx + 1
    ::continue::
  end

  if not start_idx or start_idx > len then
    return {}, 0
  end

  local end_idx = len + 1
  local scan = start_idx
  while scan <= len do
    local idx = find(input, ">", scan, true)
    if not idx then
      break
    end
    if idx == start_idx then
      end_idx = idx
      break
    end
    local prev = byte(input, idx - 1)
    if prev == 10 or prev == 13 then
      end_idx = idx
      break
    end
    scan = idx + 1
  end

  local seq = {}
  local n = 0
  for i = start_idx, end_idx - 1 do
    local c = BASE_MAP[byte(input, i)]
    if c ~= nil then
      n = n + 1
      seq[n] = c
    end
  end
  return seq, n
end

local function count_kmer_query(seq, n, k, mod_k, pat_code)
  if n < k then
    return 0
  end
  local counts = {}
  local code = 0
  for i = 1, k - 1 do
    code = code * 4 + seq[i]
  end
  for i = k, n do
    code = (code * 4 + seq[i]) % mod_k
    local c = counts[code]
    if c then
      counts[code] = c + 1
    else
      counts[code] = 1
    end
  end
  return counts[pat_code] or 0
end

local function fmt_pct_half_up(cnt, total)
  local val = floor((200000 * cnt + total) / (2 * total))
  local ip = floor(val / 1000)
  local fp = val % 1000
  return format("%d.%03d", ip, fp)
end

local function cmp_entry(a, b)
  if a.cnt ~= b.cnt then
    return a.cnt > b.cnt
  end
  return a.key < b.key
end

local function solve(input)
  local seq, n = extract_three(input)

  local c1 = { 0, 0, 0, 0 }
  for i = 1, n do
    local b = seq[i] + 1
    c1[b] = c1[b] + 1
  end
  local e1 = {
    { key = "A", cnt = c1[1] },
    { key = "C", cnt = c1[2] },
    { key = "G", cnt = c1[3] },
    { key = "T", cnt = c1[4] },
  }
  sort(e1, cmp_entry)

  local c2 = {}
  for i = 1, 16 do
    c2[i] = 0
  end
  if n >= 2 then
    local prev = seq[1]
    for i = 2, n do
      local cur = seq[i]
      local idx = prev * 4 + cur + 1
      c2[idx] = c2[idx] + 1
      prev = cur
    end
  end
  local e2 = {}
  local idx = 0
  for a = 0, 3 do
    for b = 0, 3 do
      idx = idx + 1
      e2[idx] = { key = BASES[a + 1] .. BASES[b + 1], cnt = c2[a * 4 + b + 1] }
    end
  end
  sort(e2, cmp_entry)

  local out = {}
  local denom1 = n > 0 and n or 1
  for i = 1, 4 do
    out[#out + 1] = format("%s %s\n", e1[i].key, fmt_pct_half_up(e1[i].cnt, denom1))
  end
  out[#out + 1] = "\n"

  local denom2 = n > 1 and (n - 1) or 1
  for i = 1, 16 do
    out[#out + 1] = format("%s %s\n", e2[i].key, fmt_pct_half_up(e2[i].cnt, denom2))
  end
  out[#out + 1] = "\n"

  for i = 1, #QUERY_SPECS do
    local q = QUERY_SPECS[i]
    local cnt = count_kmer_query(seq, n, q.k, q.mod_k, q.code)
    out[#out + 1] = format("%d\t%s\n", cnt, q.str)
  end
  return concat(out)
end

local input = io.stdin:read("*a") or ""
local raw_iters = os.getenv("BENCH_ITERS")
local iters = raw_iters and tonumber(raw_iters) or 0
if iters and iters > 0 then
  local out = ""
  for _ = 1, iters do
    local t0 = os.clock()
    out = solve(input)
    local dt = floor((os.clock() - t0) * 1e9)
    io.stderr:write(format("ITER_NS %d\n", dt))
  end
  io.stdout:write(out)
else
  io.stdout:write(solve(input))
end
