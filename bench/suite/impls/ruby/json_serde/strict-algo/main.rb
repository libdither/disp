# frozen_string_literal: true

MASK64 = (1 << 64) - 1
FNV_OFFSET = 0xCBF29CE484222325
FNV_PRIME = 1_099_511_628_211

TAG_NULL = 0
TAG_BOOL = 1
TAG_INT = 2
TAG_STR = 3
TAG_ARR = 4
TAG_OBJ = 5

class JsonNode
  attr_reader :tag, :val, :keys

  def initialize(tag, val, keys = nil)
    @tag = tag
    @val = val
    @keys = keys
  end
end

NULL_NODE = JsonNode.new(TAG_NULL, nil)
TRUE_NODE = JsonNode.new(TAG_BOOL, true)
FALSE_NODE = JsonNode.new(TAG_BOOL, false)

def generate_json(n)
  out = String.new(capacity: n * 128 + 32, encoding: Encoding::BINARY)
  out << '{"items":['
  i = 0
  while i < n
    out << "," if i > 0
    active = (i & 1) == 0 ? "true" : "false"
    opt = (i % 5) == 0 ? "null" : ((i * 17 + 3) % 1000).to_s
    score = (i * 37 + 11) % 10_000
    out << "{\"id\":#{i},\"active\":#{active},\"name\":\"item_#{i}\"," \
           "\"tags\":[#{i % 7},#{(i + 1) % 7},#{(i + 2) % 7}]," \
           "\"meta\":{\"score\":#{score},\"opt\":#{opt}}}"
    i += 1
  end
  out << "],\"count\":#{n}}"
  out
end

class Parser
  def initialize(data)
    @data = data
    @n = data.bytesize
    @pos = 0
  end

  def skip_ws
    data = @data
    n = @n
    p = @pos
    while p < n
      c = data.getbyte(p)
      break unless c == 32 || c == 9 || c == 10 || c == 13

      p += 1
    end
    @pos = p
  end

  def parse
    skip_ws
    root = parse_value
    skip_ws
    raise "trailing bytes at #{@pos}" if @pos != @n

    root
  end

  def parse_value
    skip_ws
    p = @pos
    raise "unexpected EOF" if p >= @n

    c = @data.getbyte(p)
    return parse_object if c == 123
    return parse_array if c == 91
    return JsonNode.new(TAG_STR, parse_string) if c == 34

    if c == 116
      if p + 4 <= @n && @data.byteslice(p, 4) == "true".b
        @pos = p + 4
        return TRUE_NODE
      end
      raise "invalid literal at #{p}"
    end
    if c == 102
      if p + 5 <= @n && @data.byteslice(p, 5) == "false".b
        @pos = p + 5
        return FALSE_NODE
      end
      raise "invalid literal at #{p}"
    end
    if c == 110
      if p + 4 <= @n && @data.byteslice(p, 4) == "null".b
        @pos = p + 4
        return NULL_NODE
      end
      raise "invalid literal at #{p}"
    end
    return parse_int if c == 45 || (c >= 48 && c <= 57)

    raise "unexpected byte #{c} at #{p}"
  end

  def parse_int
    data = @data
    n = @n
    p = @pos
    neg = false
    if data.getbyte(p) == 45
      neg = true
      p += 1
    end
    raise "invalid number at #{p}" if p >= n || data.getbyte(p) < 48 || data.getbyte(p) > 57

    val = 0
    while p < n
      d = data.getbyte(p) - 48
      break if d < 0 || d > 9

      val = val * 10 + d
      p += 1
    end
    @pos = p
    JsonNode.new(TAG_INT, neg ? -val : val)
  end

  def parse_string
    data = @data
    p = @pos
    raise "expected '\"' at #{p}" if p >= @n || data.getbyte(p) != 34

    start = p + 1
    end_idx = data.index('"'.b, start)
    raise "unterminated string" if end_idx.nil?

    bs = data.index("\\".b, start)
    if bs.nil? || bs > end_idx
      @pos = end_idx + 1
      return data.byteslice(start, end_idx - start)
    end
    parse_escaped_string(start)
  end

  def parse_escaped_string(start)
    data = @data
    n = @n
    p = start
    out = String.new(encoding: Encoding::BINARY)
    while p < n
      c = data.getbyte(p)
      p += 1
      if c == 34
        @pos = p
        return out
      end
      if c == 92
        raise "unterminated escape" if p >= n

        esc = data.getbyte(p)
        p += 1
        case esc
        when 34 then out << 34
        when 92 then out << 92
        when 47 then out << 47
        when 98 then out << 8
        when 102 then out << 12
        when 110 then out << 10
        when 114 then out << 13
        when 116 then out << 9
        when 117
          raise "invalid unicode escape" if p + 4 > n

          code = data.byteslice(p, 4).to_i(16)
          out << code.chr(Encoding::UTF_8).b
          p += 4
        else
          raise "invalid escape #{esc}"
        end
      else
        out << c
      end
    end
    raise "unterminated string"
  end

  def parse_array
    @pos += 1
    skip_ws
    items = []
    if @pos < @n && @data.getbyte(@pos) == 93
      @pos += 1
      return JsonNode.new(TAG_ARR, items)
    end
    loop do
      items << parse_value
      skip_ws
      raise "unterminated array" if @pos >= @n

      c = @data.getbyte(@pos)
      if c == 44
        @pos += 1
      elsif c == 93
        @pos += 1
        return JsonNode.new(TAG_ARR, items)
      else
        raise "expected ',' or ']' at #{@pos}"
      end
    end
  end

  def parse_object
    @pos += 1
    skip_ws
    keys = []
    vals = []
    if @pos < @n && @data.getbyte(@pos) == 125
      @pos += 1
      return JsonNode.new(TAG_OBJ, vals, keys)
    end
    loop do
      skip_ws
      k = parse_string
      skip_ws
      raise "expected ':' at #{@pos}" if @pos >= @n || @data.getbyte(@pos) != 58

      @pos += 1
      v = parse_value
      keys << k
      vals << v
      skip_ws
      raise "unterminated object" if @pos >= @n

      c = @data.getbyte(@pos)
      if c == 44
        @pos += 1
      elsif c == 125
        @pos += 1
        return JsonNode.new(TAG_OBJ, vals, keys)
      else
        raise "expected ',' or '}' at #{@pos}"
      end
    end
  end
end

def walk_ast(node)
  tag = node.tag
  return [1, node.val] if tag == TAG_INT

  if tag == TAG_ARR || tag == TAG_OBJ
    cnt = 1
    total = 0
    arr = node.val
    i = 0
    len = arr.length
    while i < len
      c, s = walk_ast(arr[i])
      cnt += c
      total += s
      i += 1
    end
    return [cnt, total]
  end

  [1, 0]
end

def write_json_str(s, out)
  out << 34
  len = s.bytesize
  i = 0
  simple = true
  while i < len
    b = s.getbyte(i)
    if b == 34 || b == 92 || b < 32
      simple = false
      break
    end
    i += 1
  end
  if simple
    out << s << 34
    return
  end

  i = 0
  while i < len
    b = s.getbyte(i)
    case b
    when 34 then out << '\"'
    when 92 then out << '\\\\'
    when 8 then out << '\b'
    when 12 then out << '\f'
    when 10 then out << '\n'
    when 13 then out << '\r'
    when 9 then out << '\t'
    else
      if b < 32
        out << format('\u%04x', b)
      else
        out << b
      end
    end
    i += 1
  end
  out << 34
end

def serialize_ast(node, out)
  case node.tag
  when TAG_NULL
    out << "null"
  when TAG_BOOL
    out << (node.val ? "true" : "false")
  when TAG_INT
    out << node.val.to_s
  when TAG_STR
    write_json_str(node.val, out)
  when TAG_ARR
    out << 91
    arr = node.val
    i = 0
    len = arr.length
    while i < len
      out << 44 if i > 0
      serialize_ast(arr[i], out)
      i += 1
    end
    out << 93
  else
    out << 123
    keys = node.keys
    vals = node.val
    i = 0
    len = keys.length
    while i < len
      out << 44 if i > 0
      write_json_str(keys[i], out)
      out << 58
      serialize_ast(vals[i], out)
      i += 1
    end
    out << 125
  end
end

def fnv1a_64(data)
  h = FNV_OFFSET
  len = data.bytesize
  i = 0
  while i < len
    h = ((h ^ data.getbyte(i)) * FNV_PRIME) & MASK64
    i += 1
  end
  h
end

def solve(n)
  raw = generate_json(n)
  ast = Parser.new(raw).parse
  node_count, int_sum = walk_ast(ast)

  out = String.new(capacity: raw.bytesize, encoding: Encoding::BINARY)
  serialize_ast(ast, out)
  raise "roundtrip mismatch" unless out == raw

  h = fnv1a_64(out)
  format("%d %d %d %016x\n", out.bytesize, node_count, int_sum & MASK64, h)
end

n = (ARGV[0] && !ARGV[0].strip.empty?) ? ARGV[0].to_i : 50
raw_iters = ENV["BENCH_ITERS"]
iters = raw_iters && !raw_iters.empty? ? (Integer(raw_iters, 10) rescue 0) : 0
if iters > 0
  out = nil
  iters.times do
    t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond)
    out = solve(n)
    dt = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond) - t0
    $stderr.write("ITER_NS #{dt}\n")
  end
  $stdout.write(out)
else
  $stdout.write(solve(n))
end
