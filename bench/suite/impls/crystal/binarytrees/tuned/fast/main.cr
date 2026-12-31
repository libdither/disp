class Pool
  @nodes : Slice(Tuple(Int64, Int64))

  def initialize(depth)
    @nodes = Slice.new((1_i64 << (depth + 1)) - 1, {0_i64, 0_i64})
  end

  def build(depth, root = 0_i64) : Int64
    left = root + 1
    if depth == 0
      @nodes[root] = {0_i64, 0_i64}
      return left
    end
    right = build(depth - 1, left)
    @nodes[root] = {left, right}
    build(depth - 1, right)
  end

  def check(root = 0_i64) : Int64
    left, right = @nodes[root]
    left.zero? ? 1_i64 : 1_i64 + check(left) + check(right)
  end
end

def total(depth, iterations)
  pool = Pool.new(depth)
  iterations.times.sum(0_i64) do
    pool.build(depth)
    pool.check
  end
end

depth = {(ARGV[0]?.try(&.to_i) || 10), 6}.max
puts "stretch tree of depth #{depth + 1}\t check: #{total(depth + 1, 1)}"
long_lived = Pool.new(depth)
long_lived.build(depth)
4.step(to: depth, by: 2) do |d|
  iterations = 1_i64 << (depth - d + 4)
  puts "#{iterations}\t trees of depth #{d}\t check: #{total(d, iterations)}"
end
puts "long lived tree of depth #{depth}\t check: #{long_lived.check}"
