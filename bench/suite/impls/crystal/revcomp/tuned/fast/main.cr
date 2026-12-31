def write_sequence(sequence, table)
  buffer = Bytes.new(61 * 1024)
  used = 0
  sequence.reverse_each do |base|
    next if base == 10 || base == 13
    buffer[used] = table[base]
    used += 1
    if used % 61 == 60
      buffer[used] = 10
      used += 1
      if used == buffer.size
        STDOUT.write(buffer)
        used = 0
      end
    end
  end
  STDOUT.write(buffer[0, used])
  puts unless used % 61 == 0
end

table = Bytes.new(256) { |i| i.to_u8 }
"ABCDGHKMNRSTUVWY".each_char_with_index do |c, i|
  table[c.ord] = table[c.downcase.ord] = "TVGHCDMKNYSAABWR".byte_at(i)
end
STDOUT.sync = false
input = STDIN.gets_to_end.to_slice
start = i = 0
while i < input.size
  unless input[i] == 62 && (i == 0 || input[i - 1] == 10 || input[i - 1] == 13)
    i += 1
    next
  end
  write_sequence(input[start...i], table.to_unsafe) if i > start
  line = i
  while i < input.size && input[i] != 10 && input[i] != 13
    i += 1
  end
  i += 1 if i < input.size && input[i] == 13
  i += 1 if i < input.size && input[i] == 10
  STDOUT.write(input[line...i])
  start = i
end
write_sequence(input[start..], table.to_unsafe)
