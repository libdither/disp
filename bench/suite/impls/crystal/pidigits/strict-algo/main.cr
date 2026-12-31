class Natural
  include Comparable(Natural)
  protected getter limbs : Array(UInt32)

  def initialize(value : UInt32)
    @limbs = [value]
  end

  def initialize(@limbs : Array(UInt32))
  end

  def <=>(other : Natural)
    cmp = @limbs.size <=> other.limbs.size
    return cmp unless cmp == 0
    (@limbs.size - 1).downto(0) do |i|
      cmp = @limbs[i] <=> other.limbs[i]
      return cmp unless cmp == 0
    end
    0
  end

  def multiply(factor : Int32)
    carry = 0_u64
    @limbs.map! do |word|
      product = word.to_u64 * factor.to_u64 + carry
      carry = product >> 32
      product.to_u32!
    end
    @limbs << carry.to_u32 if carry > 0
  end

  def add_multiple(other, factor)
    carry = 0_u64
    {other.limbs.size, @limbs.size}.max.times do |i|
      @limbs << 0_u32 if i == @limbs.size
      sum = @limbs[i].to_u64 + (other.limbs[i]? || 0_u32).to_u64 * factor.to_u64 + carry
      @limbs[i] = sum.to_u32!
      carry = sum >> 32
    end
    @limbs << carry.to_u32 if carry > 0
  end

  def subtract(other)
    borrow = 0_i64
    @limbs.each_index do |i|
      diff = @limbs[i].to_i64 - (other.limbs[i]? || 0_u32).to_i64 - borrow
      @limbs[i] = diff.to_u32!
      borrow = diff < 0 ? 1_i64 : 0_i64
    end
    while @limbs.size > 1 && @limbs.last == 0
      @limbs.pop
    end
  end

  def copy
    Natural.new(@limbs.dup)
  end
end

n = ARGV[0]?.try(&.to_i) || 30
num = Natural.new(1_u32)
den = Natural.new(1_u32)
# Store acc + 3*num. Its next term is (2*k+1)*(acc+3*num) + (k-1)*num.
biased = Natural.new(3_u32)
k = emitted = 0
while emitted < n
  k += 1
  biased.multiply(2 * k + 1)
  biased.add_multiple(num, k - 1)
  den.multiply(2 * k + 1)
  num.multiply(k)
  four = num.copy
  four.multiply(4)
  next if biased < four

  remainder = biased.copy
  digit = 0
  while remainder >= den
    remainder.subtract(den)
    digit += 1
  end
  upper = remainder.copy
  upper.add_multiple(num, 1)
  next if upper >= den

  print digit
  emitted += 1
  if emitted % 10 == 0 || emitted == n
    puts "#{" " * ((10 - emitted % 10) % 10)}\t:#{emitted}"
  end
  biased = remainder
  biased.multiply(10)
  num.multiply(10)
end
