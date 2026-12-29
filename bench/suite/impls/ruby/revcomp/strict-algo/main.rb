# frozen_string_literal: true

COMP_FROM = "ABCDGHKMNRSTUVWYabcdghkmnrstuvwy".b
COMP_TO = "TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR".b

def flush_section(out, header, seq_parts)
  return if header.nil? && seq_parts.empty?

  out << header unless header.nil?
  seq = seq_parts.join
  seq.tr!(COMP_FROM, COMP_TO)
  seq.reverse!
  len = seq.bytesize
  i = 0
  while i < len
    out << seq.byteslice(i, 60) << "\n"
    i += 60
  end
end

def solve(data)
  out = String.new(capacity: data.bytesize + 64, encoding: Encoding::BINARY)
  header = nil
  seq_parts = []
  crlf = "\r\n".b

  data.each_line do |line|
    if line.getbyte(0) == 62
      flush_section(out, header, seq_parts)
      header = line
      seq_parts = []
    else
      seq_parts << line.delete(crlf)
    end
  end
  flush_section(out, header, seq_parts)
  out
end

$stdin.binmode
data = $stdin.read || "".b
$stdout.binmode
$stdout.write(solve(data))
