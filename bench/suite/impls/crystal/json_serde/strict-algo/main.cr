alias Node = Nil | Bool | UInt64 | String | Array(Node) | Hash(String, Node)

def generate(n)
  String.build do |io|
    io << %({"items":[)
    n.times do |i|
      io << ',' if i > 0
      io << %({"id":#{i},"active":#{i.even?},"name":"item_#{i}",)
      io << %("tags":[#{i % 7},#{(i + 1) % 7},#{(i + 2) % 7}],)
      io << %("meta":{"score":#{(i * 37 + 11) % 10000},"opt":)
      io << (i % 5 == 0 ? "null" : (i * 17 + 3) % 1000) << "}}"
    end
    io << %(],"count":#{n}})
  end
end

# The generated grammar has unescaped ASCII strings and unsigned integers.
class Parser
  @pos = 0_i64

  def initialize(@input : String)
  end

  private def take(char)
    return false unless @input.byte_at(@pos) == char.ord
    @pos += 1
    true
  end

  private def string
    raise "expected string" unless take('"')
    start = @pos
    until take('"')
      @pos += 1
    end
    @input.byte_slice(start, @pos - start - 1)
  end

  def parse : Node
    case @input.byte_at(@pos).chr
    when '{'
      @pos += 1
      obj = Hash(String, Node).new
      until take('}')
        raise "expected comma" unless obj.empty? || take(',')
        key = string
        raise "expected colon" unless take(':')
        obj[key] = parse
      end
      obj
    when '['
      @pos += 1
      items = Array(Node).new
      until take(']')
        raise "expected comma" unless items.empty? || take(',')
        items << parse
      end
      items
    when '"'
      string
    when 't'
      @pos += 4
      true
    when 'f'
      @pos += 5
      false
    when 'n'
      @pos += 4
      nil
    else
      start = @pos
      while @input.byte_at(@pos).chr.ascii_number?
        @pos += 1
      end
      @input.byte_slice(start, @pos - start).to_u64
    end
  end
end

def walk(value : Node) : Tuple(Int64, UInt64)
  count, sum = 1_i64, 0_u64
  case value
  when UInt64
    sum = value
  when Array, Hash
    children = value.is_a?(Hash) ? value.each_value : value.each
    children.each do |child|
      c, s = walk(child)
      count += c
      sum &+= s
    end
  end
  {count, sum}
end

def serialize(io, value : Node) : Nil
  case value
  when Array
    io << '['
    value.each_with_index do |child, i|
      io << ',' if i > 0
      serialize(io, child)
    end
    io << ']'
  when Hash
    io << '{'
    value.each_with_index do |(key, child), i|
      io << ',' if i > 0
      io << '"' << key << "\":"
      serialize(io, child)
    end
    io << '}'
  when String
    io << '"' << value << '"'
  when Nil
    io << "null"
  else
    io << value
  end
end

raw = generate(ARGV[0]?.try(&.to_i64) || 50_i64)
tree = Parser.new(raw).parse
count, total = walk(tree)
encoded = String.build(raw.bytesize.to_i64) { |io| serialize(io, tree) }
raise "roundtrip mismatch" unless encoded == raw
digest = 0xcbf29ce484222325_u64
encoded.each_byte { |b| digest = (digest ^ b.to_u64) &* 1099511628211_u64 }
puts "#{encoded.bytesize} #{count} #{total} #{digest.to_s(16).rjust(16, '0')}"
