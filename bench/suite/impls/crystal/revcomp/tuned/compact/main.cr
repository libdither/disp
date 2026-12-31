def flush(seq)
  seq.reverse!.each_slice(60) do |line|
    line.each { |c| STDOUT.write_byte(c) }
    puts
  end
  seq.clear
end

seq = [] of UInt8
header = cr = false
start = true
STDIN.each_byte do |c|
  if start && c == 62
    flush(seq)
    header = true
  elsif start && !(cr && c == 10)
    header = false
  end
  cr = c == 13
  start = c == 10 || cr
  if header
    STDOUT.write_byte(c)
  elsif !start
    i = "ABCDGHKMNRSTUVWY".bytes.index(c & 223)
    seq << (i ? "TVGHCDMKNYSAABWR".byte_at(i) : c)
  end
end
flush(seq)
