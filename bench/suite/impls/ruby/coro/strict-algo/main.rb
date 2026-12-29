# frozen_string_literal: true

class Stage
  attr_accessor :prime, :next_stage

  def initialize(prime)
    @prime = prime
    @next_stage = nil
  end
end

def solve(n)
  return "" if n <= 0

  head = nil
  tail = nil
  found = 0
  cand = 2
  out = Array.new(n)

  while found < n
    cur = head
    passed = true
    while cur
      if (cand % cur.prime) == 0
        passed = false
        break
      end
      cur = cur.next_stage
    end
    if passed
      out[found] = cand.to_s
      node = Stage.new(cand)
      if tail
        tail.next_stage = node
      else
        head = node
      end
      tail = node
      found += 1
    end
    cand += 1
  end

  "#{out.join("\n")}\n"
end

n = (ARGV[0] && !ARGV[0].strip.empty?) ? ARGV[0].to_i : 100
$stdout.write(solve(n))
