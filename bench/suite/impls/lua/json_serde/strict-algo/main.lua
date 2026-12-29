local byte = string.byte
local char = string.char
local sub = string.sub
local format = string.format
local concat = table.concat
local floor = math.floor

local U32 = 4294967296

local TAG_NULL = 0
local TAG_BOOL = 1
local TAG_INT  = 2
local TAG_STR  = 3
local TAG_ARR  = 4
local TAG_OBJ  = 5

local NULL_NODE  = { TAG_NULL, nil, nil }
local TRUE_NODE  = { TAG_BOOL, true, nil }
local FALSE_NODE = { TAG_BOOL, false, nil }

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

local function generate_json(n)
  local parts = { '{"items":[' }
  local k = 1
  for i = 0, n - 1 do
    local sep = i > 0 and "," or ""
    local active = (i % 2 == 0) and "true" or "false"
    local opt = (i % 5 == 0) and "null" or format("%d", (i * 17 + 3) % 1000)
    local score = (i * 37 + 11) % 10000
    k = k + 1
    parts[k] = format(
      '%s{"id":%d,"active":%s,"name":"item_%d","tags":[%d,%d,%d],"meta":{"score":%d,"opt":%s}}',
      sep, i, active, i, i % 7, (i + 1) % 7, (i + 2) % 7, score, opt
    )
  end
  k = k + 1
  parts[k] = format('],"count":%d}', n)
  return concat(parts)
end

local function parse_json(src)
  local len = #src
  local pos = 1

  local function skip_ws()
    while pos <= len do
      local c = byte(src, pos)
      if c == 32 or c == 9 or c == 10 or c == 13 then
        pos = pos + 1
      else
        break
      end
    end
  end

  local parse_value

  local function parse_string()
    if pos > len or byte(src, pos) ~= 34 then
      error("expected '\"' at " .. pos)
    end
    local start = pos + 1
    local p = start
    while p <= len do
      local c = byte(src, p)
      if c == 34 then
        pos = p + 1
        return sub(src, start, p - 1)
      elseif c == 92 then
        local out = {}
        local q = start
        while q <= len do
          local ch = byte(src, q)
          q = q + 1
          if ch == 34 then
            pos = q
            return concat(out)
          elseif ch == 92 then
            if q > len then error("unterminated escape") end
            local esc = byte(src, q)
            q = q + 1
            if esc == 34 then out[#out + 1] = '"'
            elseif esc == 92 then out[#out + 1] = '\\'
            elseif esc == 47 then out[#out + 1] = '/'
            elseif esc == 98 then out[#out + 1] = '\b'
            elseif esc == 102 then out[#out + 1] = '\f'
            elseif esc == 110 then out[#out + 1] = '\n'
            elseif esc == 114 then out[#out + 1] = '\r'
            elseif esc == 116 then out[#out + 1] = '\t'
            elseif esc == 117 then
              if q + 3 > len then error("invalid unicode escape") end
              local code = tonumber(sub(src, q, q + 3), 16)
              out[#out + 1] = char(code % 256)
              q = q + 4
            else
              error("invalid escape")
            end
          else
            out[#out + 1] = char(ch)
          end
        end
        error("unterminated string")
      end
      p = p + 1
    end
    error("unterminated string")
  end

  local function parse_int()
    local p = pos
    local neg = false
    if byte(src, p) == 45 then
      neg = true
      p = p + 1
    end
    if p > len then error("invalid number") end
    local d0 = byte(src, p)
    if d0 < 48 or d0 > 57 then error("invalid number") end
    local val = 0
    while p <= len do
      local d = byte(src, p) - 48
      if d < 0 or d > 9 then break end
      val = val * 10 + d
      p = p + 1
    end
    pos = p
    return { TAG_INT, neg and -val or val, nil }
  end

  local function parse_array()
    pos = pos + 1
    skip_ws()
    local items = {}
    if pos <= len and byte(src, pos) == 93 then
      pos = pos + 1
      return { TAG_ARR, items, nil }
    end
    local idx = 0
    while true do
      idx = idx + 1
      items[idx] = parse_value()
      skip_ws()
      if pos > len then error("unterminated array") end
      local c = byte(src, pos)
      if c == 44 then
        pos = pos + 1
      elseif c == 93 then
        pos = pos + 1
        return { TAG_ARR, items, nil }
      else
        error("expected ',' or ']'")
      end
    end
  end

  local function parse_object()
    pos = pos + 1
    skip_ws()
    local keys = {}
    local vals = {}
    if pos <= len and byte(src, pos) == 125 then
      pos = pos + 1
      return { TAG_OBJ, vals, keys }
    end
    local idx = 0
    while true do
      skip_ws()
      local k = parse_string()
      skip_ws()
      if pos > len or byte(src, pos) ~= 58 then error("expected ':'") end
      pos = pos + 1
      local v = parse_value()
      idx = idx + 1
      keys[idx] = k
      vals[idx] = v
      skip_ws()
      if pos > len then error("unterminated object") end
      local c = byte(src, pos)
      if c == 44 then
        pos = pos + 1
      elseif c == 125 then
        pos = pos + 1
        return { TAG_OBJ, vals, keys }
      else
        error("expected ',' or '}'")
      end
    end
  end

  parse_value = function()
    skip_ws()
    if pos > len then error("unexpected EOF") end
    local c = byte(src, pos)
    if c == 123 then return parse_object()
    elseif c == 91 then return parse_array()
    elseif c == 34 then return { TAG_STR, parse_string(), nil }
    elseif c == 116 then
      if sub(src, pos, pos + 3) == "true" then pos = pos + 4; return TRUE_NODE end
      error("invalid literal")
    elseif c == 102 then
      if sub(src, pos, pos + 4) == "false" then pos = pos + 5; return FALSE_NODE end
      error("invalid literal")
    elseif c == 110 then
      if sub(src, pos, pos + 3) == "null" then pos = pos + 4; return NULL_NODE end
      error("invalid literal")
    elseif c == 45 or (c >= 48 and c <= 57) then
      return parse_int()
    end
    error("unexpected byte")
  end

  skip_ws()
  local root = parse_value()
  skip_ws()
  if pos ~= len + 1 then
    error("trailing bytes")
  end
  return root
end

local walk_nodes = 0
local walk_int_sum = 0

local function walk_ast(node)
  walk_nodes = walk_nodes + 1
  local tag = node[1]
  if tag == TAG_INT then
    walk_int_sum = walk_int_sum + node[2]
  elseif tag == TAG_ARR or tag == TAG_OBJ then
    local ch = node[2]
    for i = 1, #ch do
      walk_ast(ch[i])
    end
  end
end

local function write_json_str(s, out)
  local need_esc = false
  local n = #s
  for i = 1, n do
    local c = byte(s, i)
    if c < 32 or c == 34 or c == 92 then
      need_esc = true
      break
    end
  end
  if not need_esc then
    out[#out + 1] = '"'
    out[#out + 1] = s
    out[#out + 1] = '"'
    return
  end
  out[#out + 1] = '"'
  for i = 1, n do
    local c = byte(s, i)
    if c == 34 then out[#out + 1] = '\\"'
    elseif c == 92 then out[#out + 1] = '\\\\'
    elseif c == 8 then out[#out + 1] = '\\b'
    elseif c == 12 then out[#out + 1] = '\\f'
    elseif c == 10 then out[#out + 1] = '\\n'
    elseif c == 13 then out[#out + 1] = '\\r'
    elseif c == 9 then out[#out + 1] = '\\t'
    elseif c < 32 then out[#out + 1] = format('\\u%04x', c)
    else out[#out + 1] = char(c)
    end
  end
  out[#out + 1] = '"'
end

local function serialize_ast(node, out)
  local tag = node[1]
  if tag == TAG_NULL then
    out[#out + 1] = "null"
  elseif tag == TAG_BOOL then
    out[#out + 1] = node[2] and "true" or "false"
  elseif tag == TAG_INT then
    out[#out + 1] = format("%d", node[2])
  elseif tag == TAG_STR then
    write_json_str(node[2], out)
  elseif tag == TAG_ARR then
    out[#out + 1] = "["
    local ch = node[2]
    for i = 1, #ch do
      if i > 1 then out[#out + 1] = "," end
      serialize_ast(ch[i], out)
    end
    out[#out + 1] = "]"
  else
    out[#out + 1] = "{"
    local ks = node[3]
    local vs = node[2]
    for i = 1, #ks do
      if i > 1 then out[#out + 1] = "," end
      write_json_str(ks[i], out)
      out[#out + 1] = ":"
      serialize_ast(vs[i], out)
    end
    out[#out + 1] = "}"
  end
end

local function fnv1a64_hex(s)
  local hHi = 3421674724   -- 0xcbf29ce4
  local hLo = 2216829733   -- 0x84222325
  local n = #s
  for i = 1, n do
    local b = byte(s, i)
    local lo0 = hLo % 256
    hLo = hLo - lo0 + XOR8[lo0 * 256 + b + 1]
    local fp00 = (hLo % 65536) * 435
    local fmid = floor(fp00 / 65536) + floor(hLo / 65536) * 435
    local nextHi = (floor(fmid / 65536) + hHi * 435 + (hLo % 16777216) * 256) % U32
    hLo = (fp00 % 65536) + (fmid % 65536) * 65536
    hHi = nextHi
  end
  return format("%08x%08x", hHi, hLo)
end

local function solve(n)
  local raw = generate_json(n)
  local ast = parse_json(raw)

  walk_nodes = 0
  walk_int_sum = 0
  walk_ast(ast)

  local out = {}
  serialize_ast(ast, out)
  local s2 = concat(out)
  if s2 ~= raw then
    error("roundtrip mismatch")
  end

  local hex = fnv1a64_hex(s2)
  return format("%d %d %d %s\n", #s2, walk_nodes, walk_int_sum, hex)
end

local raw = arg and arg[1]
local n = (raw and raw ~= "") and floor(tonumber(raw)) or 50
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
