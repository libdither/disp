package main

import "core:fmt"
import "core:os"

main :: proc() {
	data, _ := os.read_entire_file(os.stdin, context.allocator)
	defer delete(data)
	lut: [256]u8
	for i in 0 ..< 256 { lut[i] = u8(i) }
	to := "TVGHCDMKNYSAABWR"
	for c, i in "ABCDGHKMNRSTUVWY" { lut[c], lut[c + 32] = to[i], to[i] }
	seq := make([dynamic]u8)
	defer delete(seq)
	line: [60]u8
	i := 0
	for {
		if i == len(data) || data[i] == '>' {
			for n := len(seq); n > 0; n -= 60 {
				m := min(60, n)
				for k in 0 ..< m { line[k] = seq[n - 1 - k] }
				fmt.println(string(line[:m]))
			}
			clear(&seq)
			if i == len(data) { break }
		}
		s := i
		for i < len(data) && data[i] != '\n' { i += 1 }
		if i < len(data) { i += 1 }
		if data[s] == '>' {
			os.write(os.stdout, data[s:i])
		} else {
			for c in data[s:i] { if c != '\r' && c != '\n' { append(&seq, lut[c]) } }
		}
	}
}
