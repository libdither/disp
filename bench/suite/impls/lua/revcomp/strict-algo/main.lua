local byte = string.byte
local find = string.find
local gsub = string.gsub
local reverse = string.reverse
local sub = string.sub
local concat = table.concat

local COMP = {}
local FROM = "ABCDGHKMNRSTUVWYabcdghkmnrstuvwy"
local TO   = "TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR"
for i = 1, #FROM do
  COMP[sub(FROM, i, i)] = sub(TO, i, i)
end

local function flush_revcomp(body, out)
  local stripped = gsub(body, "[\r\n]", "")
  local n = #stripped
  if n == 0 then
    return
  end
  local rc = gsub(reverse(stripped), ".", COMP)
  local k = #out
  for i = 1, n, 60 do
    k = k + 1
    out[k] = sub(rc, i, i + 59) .. "\n"
  end
end

local function solve(input)
  local len = #input
  if len == 0 then
    return ""
  end
  local out = {}
  local body_start = 1
  local search_pos = 1

  while search_pos <= len do
    local idx = find(input, ">", search_pos, true)
    if not idx then
      break
    end
    if idx > 1 then
      local prev = byte(input, idx - 1)
      if prev ~= 10 and prev ~= 13 then
        search_pos = idx + 1
        goto continue
      end
    end
    if idx > body_start then
      flush_revcomp(sub(input, body_start, idx - 1), out)
    end
    local eol = find(input, "[\r\n]", idx + 1)
    local h_end
    if eol then
      if byte(input, eol) == 13 and eol < len and byte(input, eol + 1) == 10 then
        h_end = eol + 1
      else
        h_end = eol
      end
    else
      h_end = len
    end
    out[#out + 1] = sub(input, idx, h_end)
    body_start = h_end + 1
    search_pos = h_end + 1
    ::continue::
  end

  if body_start <= len then
    flush_revcomp(sub(input, body_start, len), out)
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
    local dt = math.floor((os.clock() - t0) * 1e9)
    io.stderr:write(string.format("ITER_NS %d\n", dt))
  end
  io.stdout:write(out)
else
  io.stdout:write(solve(input))
end
