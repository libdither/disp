class Cache
  SENTINEL = 512
  getter size = 0
  getter evictions = 0
  @prev = Array(Int32).new(513, SENTINEL)
  @next = Array(Int32).new(513, SENTINEL)
  @values = Array(UInt64?).new(512, nil)

  private def detach(key)
    @next[@prev[key]] = @next[key]
    @prev[@next[key]] = @prev[key]
  end

  private def prepend(key)
    first = @next[SENTINEL]
    @prev[key] = SENTINEL
    @next[key] = first
    @prev[first] = key
    @next[SENTINEL] = key
  end

  def get(key)
    if value = @values[key]
      detach(key)
      prepend(key)
      value
    end
  end

  def put(key, value)
    if @values[key]
      detach(key)
    elsif @size == 256
      tail = @prev[SENTINEL]
      detach(tail)
      @values[tail] = nil
      @evictions += 1
    else
      @size += 1
    end
    @values[key] = value
    prepend(key)
  end

  def each(&)
    key = @next[SENTINEL]
    until key == SENTINEL
      yield key, @values[key].not_nil!
      key = @next[key]
    end
  end
end

PRIME = 1099511628211_u64
cache = Cache.new
state = 0x123456789abcdef0_u64
checksum = 0xcbf29ce484222325_u64
hits = misses = 0
(ARGV[0]?.try(&.to_i) || 2000).times do |step|
  state = state &* 6364136223846793005_u64 &+ 1442695040888963407_u64
  key = ((state >> 16) & 511_u64).to_i
  if (state >> 32) % 10 < 6
    value = cache.get(key)
    if value
      hits += 1
    else
      misses += 1
    end
    checksum = (checksum ^ (value || (key + 1).to_u64)) &* PRIME
  else
    cache.put(key, ((state >> 8) ^ step.to_u64) & 0xffffffff_u64)
  end
end
cache.each do |key, value|
  checksum = (checksum ^ ((key.to_u64 << 32) | value)) &* PRIME
end
puts "#{hits} #{misses} #{cache.evictions} #{cache.size} #{checksum.to_s(16).rjust(16, '0')}"
