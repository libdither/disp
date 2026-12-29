# frozen_string_literal: true

class TreeNode
  attr_reader :left, :right

  def initialize(left, right)
    @left = left
    @right = right
  end
end

def make_tree(depth)
  return TreeNode.new(nil, nil) if depth <= 0

  d1 = depth - 1
  TreeNode.new(make_tree(d1), make_tree(d1))
end

def check_tree(node)
  left = node.left
  return 1 if left.nil?

  1 + check_tree(left) + check_tree(node.right)
end

def solve(n)
  min_depth = 4
  max_depth = n > min_depth + 2 ? n : min_depth + 2
  stretch_depth = max_depth + 1

  lines = []
  lines << "stretch tree of depth #{stretch_depth}\t check: #{check_tree(make_tree(stretch_depth))}"

  long_lived = make_tree(max_depth)

  depth = min_depth
  while depth <= max_depth
    iters = 1 << (max_depth - depth + min_depth)
    chk = 0
    i = 0
    while i < iters
      chk += check_tree(make_tree(depth))
      i += 1
    end
    lines << "#{iters}\t trees of depth #{depth}\t check: #{chk}"
    depth += 2
  end

  lines << "long lived tree of depth #{max_depth}\t check: #{check_tree(long_lived)}"
  "#{lines.join("\n")}\n"
end

n = (ARGV[0] && !ARGV[0].strip.empty?) ? ARGV[0].to_i : 10
$stdout.write(solve(n))
