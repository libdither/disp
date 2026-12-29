local function make_tree(depth)
  if depth == 0 then
    return {}
  end
  local next_d = depth - 1
  return { make_tree(next_d), make_tree(next_d) }
end

local function check_tree(node)
  local l = node[1]
  if l == nil then
    return 1
  end
  return 1 + check_tree(l) + check_tree(node[2])
end

local function pow2(exp)
  local p = 1
  for _ = 1, exp do
    p = p * 2
  end
  return p
end

local function solve(n)
  local min_depth = 4
  local max_depth = n
  if min_depth + 2 > max_depth then
    max_depth = min_depth + 2
  end
  local stretch_depth = max_depth + 1

  local lines = {}
  local stretch_check = check_tree(make_tree(stretch_depth))
  lines[#lines + 1] = string.format("stretch tree of depth %d\t check: %d", stretch_depth, stretch_check)

  local long_lived = make_tree(max_depth)

  for depth = min_depth, max_depth, 2 do
    local iterations = pow2(max_depth - depth + min_depth)
    local chk = 0
    for _ = 1, iterations do
      chk = chk + check_tree(make_tree(depth))
    end
    lines[#lines + 1] = string.format("%d\t trees of depth %d\t check: %d", iterations, depth, chk)
  end

  lines[#lines + 1] = string.format("long lived tree of depth %d\t check: %d", max_depth, check_tree(long_lived))
  return table.concat(lines, "\n") .. "\n"
end

local raw = arg and arg[1]
local n = (raw and raw ~= "") and math.floor(tonumber(raw)) or 10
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
