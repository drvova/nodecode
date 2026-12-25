package mcp

import "core:crypto"
import "core:crypto/hash"
import "core:encoding/base64"
import "core:encoding/hex"
import "core:strings"

digest :: proc(text: string) -> []byte {
	return hash.hash_string(.SHA256, text, context.temp_allocator)
}

hex_of :: proc(bytes: []byte) -> string {
	encoded, _ := hex.encode(bytes, context.temp_allocator)
	return string(encoded)
}

// nonce is what nobody can guess.
nonce :: proc() -> string {
	bytes: [24]byte
	crypto.rand_bytes(bytes[:])
	return hex_of(bytes[:])
}

// url_base64 is the kind without padding that may stand in an address.
url_base64 :: proc(bytes: []byte) -> string {
	encoded, _ := base64.encode(bytes, base64.ENC_URL_TABLE, context.temp_allocator)
	return strings.trim_right(encoded, "=")
}
