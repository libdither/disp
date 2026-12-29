local floor = math.floor
local format = string.format
local concat = table.concat
local B = 16777216

local function trim(a)
  local n = a.n
  while n > 0 and a[n] == 0 do
    n = n - 1
  end
  a.n = n
end

local function cmp_mag(a, b)
  local la = a.n
  local lb = b.n
  if la ~= lb then
    return la < lb and -1 or 1
  end
  for i = la, 1, -1 do
    local ai = a[i]
    local bi = b[i]
    if ai ~= bi then
      return ai < bi and -1 or 1
    end
  end
  return 0
end

local function copy_into(dst, src)
  local n = src.n
  dst.n = n
  for i = 1, n do
    dst[i] = src[i]
  end
end

local function mul_small(a, m)
  local n = a.n
  if m == 0 or n == 0 then
    a.n = 0
    return
  end
  local carry = 0
  for i = 1, n do
    local p = a[i] * m + carry
    local q = floor(p / B)
    a[i] = p - q * B
    carry = q
  end
  while carry > 0 do
    n = n + 1
    local q = floor(carry / B)
    a[n] = carry - q * B
    carry = q
  end
  a.n = n
end

local function mul_small_into(dst, src, m)
  local n = src.n
  if m == 0 or n == 0 then
    dst.n = 0
    return
  end
  local carry = 0
  for i = 1, n do
    local p = src[i] * m + carry
    local q = floor(p / B)
    dst[i] = p - q * B
    carry = q
  end
  while carry > 0 do
    n = n + 1
    local q = floor(carry / B)
    dst[n] = carry - q * B
    carry = q
  end
  dst.n = n
end

local function add_mag(a, b)
  local la = a.n
  local lb = b.n
  if lb > la then
    for i = la + 1, lb do
      a[i] = 0
    end
    la = lb
  end
  local carry = 0
  for i = 1, lb do
    local s = a[i] + b[i] + carry
    if s >= B then
      a[i] = s - B
      carry = 1
    else
      a[i] = s
      carry = 0
    end
  end
  local i = lb + 1
  while carry > 0 and i <= la do
    local s = a[i] + carry
    if s >= B then
      a[i] = s - B
      carry = 1
    else
      a[i] = s
      carry = 0
    end
    i = i + 1
  end
  if carry > 0 then
    la = la + 1
    a[la] = carry
  end
  a.n = la
end

local function sub_mag(a, b)
  local la = a.n
  local lb = b.n
  local borrow = 0
  for i = 1, lb do
    local d = a[i] - b[i] - borrow
    if d < 0 then
      a[i] = d + B
      borrow = 1
    else
      a[i] = d
      borrow = 0
    end
  end
  local i = lb + 1
  while borrow > 0 and i <= la do
    local d = a[i] - borrow
    if d < 0 then
      a[i] = d + B
      borrow = 1
    else
      a[i] = d
      borrow = 0
    end
    i = i + 1
  end
  trim(a)
end

local function signed_add_pos(acc_neg, acc, pos)
  if not acc_neg then
    add_mag(acc, pos)
    return false
  end
  local c = cmp_mag(acc, pos)
  if c > 0 then
    sub_mag(acc, pos)
    return true
  elseif c == 0 then
    acc.n = 0
    return false
  else
    local lp = pos.n
    local la = acc.n
    if lp > la then
      for i = la + 1, lp do
        acc[i] = 0
      end
    end
    local borrow = 0
    for i = 1, lp do
      local d = pos[i] - acc[i] - borrow
      if d < 0 then
        acc[i] = d + B
        borrow = 1
      else
        acc[i] = d
        borrow = 0
      end
    end
    acc.n = lp
    trim(acc)
    return false
  end
end

local DIGITS = { [0] = "0", "1", "2", "3", "4", "5", "6", "7", "8", "9" }

local function solve(n)
  local acc = { n = 0 }
  local acc_neg = false
  local den = { n = 1, 1 }
  local num = { n = 1, 1 }

  local tmp = { n = 0 }
  local qd = { n = 0 }
  local rem = { n = 0 }
  local aux = { n = 0 }

  local k = 0
  local emitted = 0
  local col = 0
  local line = {}
  local out = {}

  while emitted < n do
    k = k + 1
    local k2 = 2 * k + 1

    mul_small_into(aux, num, 2)
    acc_neg = signed_add_pos(acc_neg, acc, aux)
    mul_small(acc, k2)
    if acc.n == 0 then
      acc_neg = false
    end
    mul_small(den, k2)
    mul_small(num, k)

    if not acc_neg and cmp_mag(acc, num) >= 0 then
      mul_small_into(tmp, num, 3)
      add_mag(tmp, acc)

      local lt = tmp.n
      local ld = den.n
      local q = 0
      if lt == ld then
        if ld == 1 then
          q = floor(tmp[1] / den[1])
        else
          q = floor((tmp[lt] * B + tmp[lt - 1]) / (den[ld] * B + den[ld - 1]))
        end
      elseif lt > ld then
        q = floor((tmp[lt] * B + tmp[lt - 1]) / den[ld])
      end

      mul_small_into(qd, den, q)
      while cmp_mag(tmp, qd) < 0 do
        q = q - 1
        sub_mag(qd, den)
      end
      copy_into(rem, tmp)
      sub_mag(rem, qd)
      while cmp_mag(rem, den) >= 0 do
        q = q + 1
        sub_mag(rem, den)
      end

      copy_into(aux, rem)
      add_mag(aux, num)
      if cmp_mag(aux, den) < 0 then
        emitted = emitted + 1
        col = col + 1
        line[col] = DIGITS[q]
        if col == 10 then
          out[#out + 1] = format("%s\t:%d\n", concat(line, "", 1, 10), emitted)
          col = 0
        end

        mul_small_into(aux, num, 3)
        local c = cmp_mag(rem, aux)
        if c >= 0 then
          sub_mag(rem, aux)
          copy_into(acc, rem)
          acc_neg = false
        else
          sub_mag(aux, rem)
          copy_into(acc, aux)
          acc_neg = true
        end
        mul_small(acc, 10)
        if acc.n == 0 then
          acc_neg = false
        end
        mul_small(num, 10)
      end
    end
  end

  if col > 0 then
    for j = col + 1, 10 do
      line[j] = " "
    end
    out[#out + 1] = format("%s\t:%d\n", concat(line, "", 1, 10), emitted)
  end
  return concat(out)
end

local raw = arg and arg[1]
local n = (raw and raw ~= "") and floor(tonumber(raw)) or 30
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
