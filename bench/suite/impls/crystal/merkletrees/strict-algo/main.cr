def mix(x : UInt64)
  x = (x ^ (x >> 30)) &* 0xbf58476d1ce4e5b9_u64
  x = (x ^ (x >> 27)) &* 0x94d049bb133111eb_u64
  x ^ (x >> 31)
end

def combine(left, right)
  mix(left ^ ((right << 17) | (right >> 47)) ^ 0xd1b54a32d192ed03_u64)
end

class Tree
  getter digest : UInt64
  @left : Tree?
  @right : Tree?

  def initialize(depth : Int32, index : UInt64)
    if depth == 0
      @digest = mix(index ^ 0x9e3779b97f4a7c15_u64)
    else
      left = @left = Tree.new(depth - 1, index << 1)
      right = @right = Tree.new(depth - 1, (index << 1) | 1_u64)
      @digest = combine(left.digest, right.digest)
    end
  end

  def verify : Int64
    return 1_i64 unless left = @left
    right = @right.not_nil!
    l, r = left.verify, right.verify
    return 0_i64 if l == 0 || r == 0 || @digest != combine(left.digest, right.digest)
    1_i64 + l + r
  end
end

root = Tree.new(ARGV[0]?.try(&.to_i) || 10, 0_u64)
puts "#{root.digest.to_s(16).rjust(16, '0')} #{root.verify}"
