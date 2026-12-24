package sys

// The longest line anybody is read.
MAX_LINE :: 64 * 1024 * 1024

// Lines reads a descriptor line by line.
Lines :: struct {
	fd:         FD,
	buffer:     [dynamic]byte,
	start, end: int,
}

// next_line is good until the next call. false is the end, or a line past MAX_LINE.
next_line :: proc(l: ^Lines) -> (line: string, ok: bool) {
	looked := l.start
	for {
		for i in looked ..< l.end {
			if l.buffer[i] == '\n' {
				line = string(l.buffer[l.start:i])
				l.start = i + 1
				return line, true
			}
		}
		looked = l.end
		if l.start > 0 {
			copy(l.buffer[:], l.buffer[l.start:l.end])
			looked -= l.start
			l.end -= l.start
			l.start = 0
		}
		if l.end == len(l.buffer) {
			if l.end >= MAX_LINE {
				return "", false
			}
			resize(&l.buffer, max(65536, 2 * len(l.buffer)))
		}
		n := read(l.fd, l.buffer[l.end:])
		if n <= 0 {
			if l.end > l.start {
				// A last line without its end, as a file or a careless program leaves it.
				line = string(l.buffer[l.start:l.end])
				l.start, l.end = 0, 0
				return line, true
			}
			return "", false
		}
		l.end += n
	}
}
