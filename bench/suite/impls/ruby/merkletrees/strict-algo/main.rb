# frozen_string_literal: true

MASK64 = (1 << 64) - 1
LEAF_SALT = 0x9E3779B97F4A7C15
NODE_SALT = 0xD1B54A32D192ED03
M1 = 0xBF58476D1CE4E5B9
M2 = 0x94D049BB133111EB

class MerkleNode
  attr_reader :hash_val, :left, :right

  def initialize(hash_val, left, right)
    @hash_val = hash_val
    @left = left
    @right = right
  end
end

def mix64(x)
  x = ((x ^ (x >> 30)) * M1) & MASK64
  x = ((x ^ (x >> 27)) * M2) & MASK64
  (x ^ (x >> 31)) & MASK64
end

def node_hash(lh, rh)
  rot = ((rh << 17) | (rh >> 47)) & MASK64
  mix64((lh ^ rot ^ NODE_SALT) & MASK64)
end

def build_tree(depth, idx)
  return MerkleNode.new(mix64((idx ^ LEAF_SALT) & MASK64), nil, nil) if depth == 0

  d1 = depth - 1
  next_idx = idx << 1
  left = build_tree(d1, next_idx)
  right = build_tree(d1, next_idx | 1)
  MerkleNode.new(node_hash(left.hash_val, right.hash_val), left, right)
end

def verify_tree(node)
  left = node.left
  right = node.right
  return 1 if left.nil? || right.nil?

  lc = verify_tree(left)
  rc = verify_tree(right)
  return 0 if lc == 0 || rc == 0 || node.hash_val != node_hash(left.hash_val, right.hash_val)

  1 + lc + rc
end

def solve(depth)
  root = build_tree(depth, 0)
  verified = verify_tree(root)
  format("%016x %d\n", root.hash_val, verified)
end

depth = (ARGV[0] && !ARGV[0].strip.empty?) ? ARGV[0].to_i : 10
raw_iters = ENV["BENCH_ITERS"]
iters = raw_iters && !raw_iters.empty? ? (Integer(raw_iters, 10) rescue 0) : 0
if iters > 0
  out = nil
  iters.times do
    t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond)
    out = solve(depth)
    dt = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond) - t0
    $stderr.write("ITER_NS #{dt}\n")
  end
  $stdout.write(out)
else
  $stdout.write(solve(depth))
end
