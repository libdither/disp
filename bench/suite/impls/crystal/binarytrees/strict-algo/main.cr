class Tree
  @left : Tree?
  @right : Tree?

  def initialize(depth : Int32)
    if depth > 0
      @left = Tree.new(depth - 1)
      @right = Tree.new(depth - 1)
    end
  end

  def check : Int64
    return 1_i64 unless left = @left
    1_i64 + left.check + @right.not_nil!.check
  end
end

depth = {(ARGV[0]?.try(&.to_i) || 10), 6}.max
puts "stretch tree of depth #{depth + 1}\t check: #{Tree.new(depth + 1).check}"
long_lived = Tree.new(depth)
4.step(to: depth, by: 2) do |d|
  iterations = 1_i64 << (depth - d + 4)
  total = 0_i64
  iterations.times { total += Tree.new(d).check }
  puts "#{iterations}\t trees of depth #{d}\t check: #{total}"
end
puts "long lived tree of depth #{depth}\t check: #{long_lived.check}"
