class Tree
  def initialize(d)
    @nodes = Array(Tree).new(d > 0 ? 2 : 0) { Tree.new(d - 1) }
  end

  def check : Int64
    @nodes.sum(1_i64, &.check)
  end
end

n = {(ARGV[0]? || "10").to_i, 6}.max
puts "stretch tree of depth #{n + 1}\t check: #{Tree.new(n + 1).check}"
tree = Tree.new(n)
4.step(to: n, by: 2) do |d|
  count = 1_i64 << (n + 4 - d)
  puts "#{count}\t trees of depth #{d}\t check: #{count.times.sum { Tree.new(d).check }}"
end
puts "long lived tree of depth #{n}\t check: #{tree.check}"
