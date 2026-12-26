package programs

import "../sys"
import "core:time"

// Peer is a child that is talked with for as long as it is wanted.
Peer :: struct {
	to, from: sys.FD,
	child:    Child,
}

// How long one may take to end by itself, once nothing more comes to it.
@(private)
LAST_WORDS :: 500 * time.Millisecond

// say writes all of it. false is that the peer does not listen any more.
say :: proc(p: Peer, text: string) -> bool {
	rest := transmute([]byte)text
	for len(rest) > 0 {
		n := sys.write(p.to, rest)
		if n <= 0 {
			return false
		}
		rest = rest[n:]
	}
	return true
}
