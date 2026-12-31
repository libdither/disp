def flush(sequence)
  sequence.reverse_each.with_index do |base, i|
    STDOUT.write_byte(base)
    STDOUT.write_byte(10_u8) if i % 60 == 59
  end
  STDOUT.write_byte(10_u8) unless sequence.size % 60 == 0
  sequence.clear
end

complement = Array.new(256) { |i| i.to_u8 }
"ABCDGHKMNRSTUVWY".each_char_with_index do |c, i|
  complement[c.ord] = complement[c.downcase.ord] = "TVGHCDMKNYSAABWR".byte_at(i)
end
STDOUT.sync = false
sequence = [] of UInt8
input = STDIN.gets_to_end.to_slice
i = 0
while i < input.size
  start = i
  while i < input.size && input[i] != 13 && input[i] != 10
    i += 1
  end
  stop = i
  i += 1 if i < input.size && input[i] == 13
  i += 1 if i < input.size && input[i] == 10
  if input[start] == '>'.ord
    flush(sequence)
    STDOUT.write(input[start...i])
  else
    input[start...stop].each { |c| sequence << complement[c] }
  end
end
flush(sequence)
