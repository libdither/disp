def source
  output = Channel(Int32).new
  spawn do
    i = 2
    loop do
      output.send(i)
      i += 1
    end
  end
  output
end

def filter(input, prime)
  output = Channel(Int32).new
  spawn do
    loop do
      value = input.receive
      output.send(value) unless value % prime == 0
    end
  end
  output
end

head = source
(ARGV[0]?.try(&.to_i) || 100).times do
  prime = head.receive
  puts prime
  head = filter(head, prime)
end
