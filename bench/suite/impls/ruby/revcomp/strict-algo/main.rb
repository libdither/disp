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
raw_iters = ENV["BENCH_ITERS"]
iters = raw_iters && !raw_iters.empty? ? (Integer(raw_iters, 10) rescue 0) : 0
if iters > 0
  out = nil
  iters.times do
    t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond)
    out = solve(data)
    dt = Process.clock_gettime(Process::CLOCK_MONOTONIC, :nanosecond) - t0
    $stderr.write("ITER_NS #{dt}\n")
  end
  $stdout.write(out)
else
  $stdout.write(solve(data))
end
