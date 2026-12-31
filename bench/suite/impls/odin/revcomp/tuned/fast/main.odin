package main

import "core:os"
import "core:thread"

Section :: struct {
	hdr:     []u8,
	body:    []u8,
	out:     []u8,
	out_len: int,
	lut:     ^[256]u8,
}

process_section :: proc(sec: ^Section) {
	#no_bounds_check {
		body := sec.body
		if len(body) == 0 { return }
		lut := sec.lut
		dst := make([]u8, len(body) + len(body) / 60 + 4)
		op, col := 0, 0
		i := len(body)
		for i > 0 {
			need := 60 - col
			if i >= need {
				for _ in 0 ..< need {
					i -= 1
					b := body[i]
					if b <= '\r' && (b == '\n' || b == '\r') { break }
					dst[op] = lut[b]
					op += 1
					col += 1
				}
				if col == 60 {
					dst[op] = '\n'
					op += 1
					col = 0
				}
			} else {
				i -= 1
				b := body[i]
				if b != '\n' && b != '\r' {
					dst[op] = lut[b]
					op += 1
					col += 1
					if col == 60 {
						dst[op] = '\n'
						op += 1
						col = 0
					}
				}
			}
		}
		if col > 0 {
			dst[op] = '\n'
			op += 1
		}
		sec.out = dst
		sec.out_len = op
	}
}

main :: proc() {
	data, err := os.read_entire_file(os.stdin, context.allocator)
	if err != nil { panic("read failed") }
	defer delete(data)

	lut: [256]u8
	for i in 0 ..< 256 { lut[i] = u8(i) }
	from := "ABCDGHKMNRSTUVWY"
	to := "TVGHCDMKNYSAABWR"
	for i in 0 ..< len(from) {
		lut[from[i]] = to[i]
		lut[from[i] + 32] = to[i]
	}

	secs := make([dynamic]Section)
	defer {
		for s in secs { delete(s.out) }
		delete(secs)
	}

	pos := 0
	for pos < len(data) {
		hdr: []u8
		if data[pos] == '>' {
			end := pos
			for end < len(data) && data[end] != '\n' { end += 1 }
			if end < len(data) { end += 1 }
			hdr = data[pos:end]
			pos = end
		}
		next := pos
		for next < len(data) && data[next] != '>' { next += 1 }
		append(&secs, Section{hdr = hdr, body = data[pos:next], lut = &lut})
		pos = next
	}

	if len(secs) > 1 && len(data) >= 256 * 1024 {
		threads: [16]^thread.Thread
		spawned := 0
		last := len(secs) - 1
		for idx in 0 ..< last {
			if spawned < len(threads) {
				threads[spawned] = thread.create_and_start_with_poly_data(&secs[idx], process_section)
				spawned += 1
			} else {
				process_section(&secs[idx])
			}
		}
		process_section(&secs[last])
		for idx in 0 ..< spawned {
			thread.join(threads[idx])
			thread.destroy(threads[idx])
		}
	} else {
		for &s in secs { process_section(&s) }
	}

	for s in secs {
		if len(s.hdr) > 0 { os.write(os.stdout, s.hdr) }
		if s.out_len > 0 { os.write(os.stdout, s.out[:s.out_len]) }
	}
}
