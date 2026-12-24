package link

import "core:strings"

// A QR code of the machine's address, for a phone's camera: bytes mode, error
// correction level M, the smallest version that holds the text and the mask the
// standard scores best. The steps and tables are Project Nayuki's QR Code
// generator's (MIT License, copyright Project Nayuki).

// Error correction codewords in each block, versions 1 to 40, level M.
@(private)
ECC := [40]int{10, 16, 26, 18, 24, 16, 18, 22, 22, 26, 30, 22, 22, 24, 24, 28, 28, 26, 26, 26, 26, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28, 28}

// The blocks the codewords are cut into.
@(private)
BLOCKS := [40]int{1, 1, 1, 2, 2, 4, 4, 4, 5, 5, 5, 8, 9, 9, 10, 10, 11, 13, 14, 16, 17, 17, 18, 20, 21, 23, 25, 26, 28, 29, 31, 33, 35, 37, 38, 40, 43, 45, 47, 49}

@(private)
times :: proc(x, y: byte) -> byte {
	z := 0
	for i := uint(8); i > 0; i -= 1 {
		z = z << 1 ~ (z >> 7) * 0x11d
		if y >> (i - 1) & 1 == 1 {
			z ~= int(x)
		}
	}
	return byte(z)
}

@(private)
raw_modules :: proc(version: int) -> int {
	count := (16 * version + 128) * version + 64
	if version >= 2 {
		aligns := version / 7 + 2
		count -= (25 * aligns - 10) * aligns - 55
		if version >= 7 {
			count -= 36
		}
	}
	return count
}

@(private)
data_codewords :: proc(version: int) -> int {
	return raw_modules(version) / 8 - ECC[version - 1] * BLOCKS[version - 1]
}

// codewords is the text with its error correction, in the order it is drawn.
@(private)
codewords :: proc(text: string, version: int) -> []byte {
	data := make([]byte, data_codewords(version), context.temp_allocator)
	at := 0
	put :: proc(data: []byte, at: ^int, value, width: int) {
		for i := width - 1; i >= 0; i -= 1 {
			data[at^ >> 3] |= byte(value >> uint(i) & 1) << uint(7 - at^ & 7)
			at^ += 1
		}
	}
	put(data, &at, 4, 4)
	put(data, &at, len(text), 8 if version < 10 else 16)
	for c in transmute([]byte)text {
		put(data, &at, int(c), 8)
	}
	at += min(4, 8 * len(data) - at)
	for i, pad := (at + 7) / 8, byte(0xec); i < len(data); i, pad = i + 1, pad ~ 0xfd {
		data[i] = pad
	}

	ecc, blocks := ECC[version - 1], BLOCKS[version - 1]
	divisor := make([]byte, ecc, context.temp_allocator)
	divisor[ecc - 1] = 1
	root := byte(1)
	for _ in 0 ..< ecc {
		for j in 0 ..< ecc {
			divisor[j] = times(divisor[j], root)
			if j + 1 < ecc {
				divisor[j] ~= divisor[j + 1]
			}
		}
		root = times(root, 2)
	}
	raw := raw_modules(version) / 8
	short, length := blocks - raw % blocks, raw / blocks - ecc
	pieces := make([][]byte, blocks, context.temp_allocator)
	checks := make([][]byte, blocks, context.temp_allocator)
	start := 0
	for i in 0 ..< blocks {
		end := start + length + (0 if i < short else 1)
		pieces[i] = data[start:end]
		start = end
		check := make([]byte, ecc, context.temp_allocator)
		for b in pieces[i] {
			factor := b ~ check[0]
			copy(check, check[1:])
			check[ecc - 1] = 0
			for &c, j in check {
				c ~= times(divisor[j], factor)
			}
		}
		checks[i] = check
	}
	out := make([dynamic]byte, 0, raw, context.temp_allocator)
	for i in 0 ..= length {
		for piece in pieces {
			if i < len(piece) {
				append(&out, piece[i])
			}
		}
	}
	for i in 0 ..< ecc {
		for check in checks {
			append(&out, check[i])
		}
	}
	return out[:]
}

@(private)
Code :: struct {
	size:        int,
	dark, fixed: []bool,
}

@(private)
pattern :: proc(c: ^Code, x, y: int, on: bool) {
	c.dark[y * c.size + x], c.fixed[y * c.size + x] = on, true
}

@(private)
masked :: proc(mask, x, y: int) -> bool {
	switch mask {
	case 0: return (x + y) % 2 == 0
	case 1: return y % 2 == 0
	case 2: return x % 3 == 0
	case 3: return (x + y) % 3 == 0
	case 4: return (x / 3 + y / 2) % 2 == 0
	case 5: return x * y % 2 + x * y % 3 == 0
	case 6: return (x * y % 2 + x * y % 3) % 2 == 0
	}
	return ((x + y) % 2 + x * y % 3) % 2 == 0
}

@(private)
apply :: proc(c: ^Code, mask: int) {
	for y in 0 ..< c.size {
		for x in 0 ..< c.size {
			if at := y * c.size + x; !c.fixed[at] && masked(mask, x, y) {
				c.dark[at] = !c.dark[at]
			}
		}
	}
}

@(private)
draw_format :: proc(c: ^Code, mask: int) {
	// Level M's two bits are 00.
	rest := mask
	for _ in 0 ..< 10 {
		rest = rest << 1 ~ (rest >> 9) * 0x537
	}
	bits := (mask << 10 | rest) ~ 0x5412
	on :: proc(bits, i: int) -> bool {return bits >> uint(i) & 1 == 1}
	for i in 0 ..= 5 {
		pattern(c, 8, i, on(bits, i))
	}
	pattern(c, 8, 7, on(bits, 6))
	pattern(c, 8, 8, on(bits, 7))
	pattern(c, 7, 8, on(bits, 8))
	for i in 9 ..< 15 {
		pattern(c, 14 - i, 8, on(bits, i))
	}
	for i in 0 ..< 8 {
		pattern(c, c.size - 1 - i, 8, on(bits, i))
	}
	for i in 8 ..< 15 {
		pattern(c, 8, c.size - 15 + i, on(bits, i))
	}
	pattern(c, 8, c.size - 8, true)
}

@(private)
penalty :: proc(c: ^Code) -> (score: int) {
	FINDERS := [2][11]bool{{true, false, true, true, true, false, true, false, false, false, false}, {false, false, false, false, true, false, true, true, true, false, true}}
	line := make([]bool, c.size, context.temp_allocator)
	total := 0
	for across in 0 ..< 2 {
		for a in 0 ..< c.size {
			for b in 0 ..< c.size {
				line[b] = c.dark[a * c.size + b] if across == 0 else c.dark[b * c.size + a]
				total += int(line[b])
			}
			run := 1
			for b in 1 ..= c.size {
				if b < c.size && line[b] == line[b - 1] {
					run += 1
					continue
				}
				if run >= 5 {
					score += run - 2
				}
				run = 1
			}
			for b in 0 ..= c.size - 11 {
				for finder in FINDERS {
					same := true
					for want, i in finder {
						same &= line[b + i] == want
					}
					score += 40 * int(same)
				}
			}
		}
	}
	for y in 0 ..< c.size - 1 {
		for x in 0 ..< c.size - 1 {
			at := y * c.size + x
			if v := c.dark[at]; v == c.dark[at + 1] && v == c.dark[at + c.size] && v == c.dark[at + c.size + 1] {
				score += 3
			}
		}
	}
	modules := c.size * c.size
	return score + 10 * (abs(10 * total - 10 * modules) / modules)
}

// qr_rows is a text of at most 2331 bytes as a QR code with `margin` light
// modules around it: a string a row, '1' dark and '0' light. nil when it does not fit.
qr_rows :: proc(text: string, margin := 2, allocator := context.allocator) -> []string {
	version := 1
	for ; version <= 40; version += 1 {
		if 4 + (8 if version < 10 else 16) + 8 * len(text) <= 8 * data_codewords(version) {
			break
		}
	}
	if version > 40 {
		return nil
	}
	c: Code
	c.size = 17 + 4 * version
	c.dark = make([]bool, c.size * c.size, context.temp_allocator)
	c.fixed = make([]bool, c.size * c.size, context.temp_allocator)
	for i in 0 ..< c.size {
		pattern(&c, 6, i, i % 2 == 0)
		pattern(&c, i, 6, i % 2 == 0)
	}
	for corner in ([][2]int{{3, 3}, {c.size - 4, 3}, {3, c.size - 4}}) {
		for dy in -4 ..= 4 {
			for dx in -4 ..= 4 {
				x, y := corner.x + dx, corner.y + dy
				if x >= 0 && x < c.size && y >= 0 && y < c.size {
					ring := max(abs(dx), abs(dy))
					pattern(&c, x, y, ring != 2 && ring != 4)
				}
			}
		}
	}
	if version >= 2 {
		count := version / 7 + 2
		step := (8 * version + 3 * count + 5) / (4 * count - 4) * 2
		where_ :: proc(i, count, step, size: int) -> int {return 6 if i == 0 else size - 7 - step * (count - 1 - i)}
		for i in 0 ..< count {
			for j in 0 ..< count {
				if (i == 0 && (j == 0 || j == count - 1)) || (i == count - 1 && j == 0) {
					continue
				}
				for dy in -2 ..= 2 {
					for dx in -2 ..= 2 {
						pattern(&c, where_(j, count, step, c.size) + dx, where_(i, count, step, c.size) + dy, max(abs(dx), abs(dy)) != 1)
					}
				}
			}
		}
	}
	draw_format(&c, 0)
	if version >= 7 {
		rest := version
		for _ in 0 ..< 12 {
			rest = rest << 1 ~ (rest >> 11) * 0x1f25
		}
		bits := version << 12 | rest
		for i in 0 ..< 18 {
			a, b := c.size - 11 + i % 3, i / 3
			pattern(&c, a, b, bits >> uint(i) & 1 == 1)
			pattern(&c, b, a, bits >> uint(i) & 1 == 1)
		}
	}
	// Two columns at a time from the right, up then down, past the timing pattern.
	drawn := codewords(text, version)
	i := 0
	for right := c.size - 1; right >= 1; right -= 2 {
		if right == 6 {
			right = 5
		}
		for vertical in 0 ..< c.size {
			for j in 0 ..< 2 {
				x := right - j
				y := c.size - 1 - vertical if (right + 1) & 2 == 0 else vertical
				if !c.fixed[y * c.size + x] && i < 8 * len(drawn) {
					c.dark[y * c.size + x] = drawn[i >> 3] >> uint(7 - i & 7) & 1 == 1
					i += 1
				}
			}
		}
	}
	best, lowest := 0, max(int)
	for mask in 0 ..< 8 {
		apply(&c, mask)
		draw_format(&c, mask)
		if p := penalty(&c); p < lowest {
			best, lowest = mask, p
		}
		apply(&c, mask)
	}
	apply(&c, best)
	draw_format(&c, best)

	rows := make([]string, c.size + 2 * margin, allocator)
	for &row, y in rows {
		b := strings.builder_make(allocator)
		for x in 0 ..< len(rows) {
			mx, my := x - margin, y - margin
			inside := mx >= 0 && mx < c.size && my >= 0 && my < c.size
			strings.write_byte(&b, '1' if inside && c.dark[my * c.size + mx] else '0')
		}
		row = strings.to_string(b)
	}
	return rows
}

// qr_text is a code for a terminal, two rows a line. The light modules are the
// ones drawn, for most terminals are dark.
@(private)
qr_text :: proc(rows: []string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for y := 0; y < len(rows); y += 2 {
		for x in 0 ..< len(rows[y]) {
			above := rows[y][x] == '0'
			below := y + 1 < len(rows) && rows[y + 1][x] == '0'
			strings.write_string(&b, "█" if above && below else "▀" if above else "▄" if below else " ")
		}
		strings.write_byte(&b, '\n')
	}
	return strings.to_string(b)
}
