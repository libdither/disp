local function solve(n)
  if n <= 0 then
    return ""
  end
  local head = nil
  local tail = nil
  local found = 0
  local cand = 2
  local out = {}
  while found < n do
    local passed = true
    local cur = head
    while cur ~= nil do
      if cand % cur.prime == 0 then
        passed = false
        break
      end
      cur = cur.next
    end
    if passed then
      found = found + 1
      out[found] = string.format("%d", cand)
      local node = { prime = cand, next = nil }
      if tail ~= nil then
        tail.next = node
      else
        head = node
      end
      tail = node
    end
    cand = cand + 1
  end
  return table.concat(out, "\n") .. "\n"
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
