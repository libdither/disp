import benchmark

fn comp_byte(b: Int) -> Int {
  case b {
    65 | 97 -> 84
    66 | 98 -> 86
    67 | 99 -> 71
    68 | 100 -> 72
    71 | 103 -> 67
    72 | 104 -> 68
    75 | 107 -> 77
    77 | 109 -> 75
    78 | 110 -> 78
    82 | 114 -> 89
    83 | 115 -> 83
    84 | 116 -> 65
    85 | 117 -> 65
    86 | 118 -> 66
    87 | 119 -> 87
    89 | 121 -> 82
    _ -> b
  }
}

fn build_comp_table(i: Int, acc: BitArray) -> BitArray {
  case i >= 256 {
    True -> acc
    False -> {
      let c = comp_byte(i)
      build_comp_table(i + 1, <<acc:bits, c:8>>)
    }
  }
}

fn scan_line_end(data: BitArray, len: Int, pos: Int) -> Int {
  case pos >= len {
    True -> pos
    False ->
      case benchmark.byte_at(data, pos) {
        10 | 13 -> pos
        _ -> scan_line_end(data, len, pos + 1)
      }
  }
}

fn next_line_start(data: BitArray, len: Int, pos: Int) -> Int {
  case pos >= len {
    True -> pos
    False ->
      case benchmark.byte_at(data, pos) == 13 && pos + 1 < len && benchmark.byte_at(data, pos + 1) == 10 {
        True -> pos + 2
        False -> pos + 1
      }
  }
}

fn revcomp_line(seq: BitArray, pos: Int, rem: Int, tbl: BitArray, line: BitArray) -> BitArray {
  case rem <= 0 {
    True -> <<line:bits, 10:8>>
    False -> {
      let c = benchmark.byte_at(tbl, benchmark.byte_at(seq, pos))
      revcomp_line(seq, pos - 1, rem - 1, tbl, <<line:bits, c:8>>)
    }
  }
}

fn emit_revcomp(seq: BitArray, pos: Int, tbl: BitArray, out: List(BitArray)) -> List(BitArray) {
  case pos <= 0 {
    True -> out
    False -> {
      let m = case pos >= 60 {
        True -> 60
        False -> pos
      }
      let line = revcomp_line(seq, pos - 1, m, tbl, <<>>)
      emit_revcomp(seq, pos - m, tbl, [line, ..out])
    }
  }
}

fn flush_section(
  data: BitArray,
  hdr_start: Int,
  hdr_end: Int,
  parts: List(BitArray),
  tbl: BitArray,
  out: List(BitArray),
) -> List(BitArray) {
  case hdr_start < 0 && parts == [] {
    True -> out
    False -> {
      let out1 = case hdr_start >= 0 {
        True -> [benchmark.bit_part(data, hdr_start, hdr_end - hdr_start), ..out]
        False -> out
      }
      let seq = benchmark.iolist_to_bits(benchmark.reverse(parts))
      emit_revcomp(seq, benchmark.bit_size_bytes(seq), tbl, out1)
    }
  }
}

fn process_loop(
  data: BitArray,
  len: Int,
  pos: Int,
  hdr_start: Int,
  hdr_end: Int,
  parts: List(BitArray),
  tbl: BitArray,
  out: List(BitArray),
) -> List(BitArray) {
  case pos >= len {
    True -> flush_section(data, hdr_start, hdr_end, parts, tbl, out)
    False -> {
      let content_end = scan_line_end(data, len, pos)
      let npos = next_line_start(data, len, content_end)
      case pos < content_end && benchmark.byte_at(data, pos) == 62 {
        True -> {
          let out1 = flush_section(data, hdr_start, hdr_end, parts, tbl, out)
          process_loop(data, len, npos, pos, npos, [], tbl, out1)
        }
        False -> {
          let parts2 = case content_end > pos {
            True -> [benchmark.bit_part(data, pos, content_end - pos), ..parts]
            False -> parts
          }
          process_loop(data, len, npos, hdr_start, hdr_end, parts2, tbl, out)
        }
      }
    }
  }
}

pub fn main(_args: List(String)) -> Nil {
  let data = benchmark.read_stdin()
  let len = benchmark.bit_size_bytes(data)
  let tbl = build_comp_table(0, <<>>)
  benchmark.run(fn() {
    let out = process_loop(data, len, 0, -1, -1, [], tbl, [])
    benchmark.iolist_to_bits(benchmark.reverse(out))
  })
}
