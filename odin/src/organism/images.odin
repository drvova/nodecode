package organism

import "core:crypto/hash"
import "core:encoding/hex"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"

// Images a session was shown are files named by what is in them, so the log
// holds a name and the same picture is kept once.

MAX_IMAGE :: 5 * 1024 * 1024

Image :: struct {
	file, media: string,
}

// keep_image stores what a person or an evaluation shows the model.
keep_image :: proc(o: ^Organism, data: []byte) -> (image: Image, problem: string) {
	media, ending: string
	if media, ending, problem = image_kind(data); problem != "" {
		return {}, problem
	}
	name := string(hex.encode(hash.hash_bytes(.SHA256, data, context.temp_allocator), context.temp_allocator))
	image = {fmt.aprintf("%s/%s.%s", o.images, name, ending), media}
	if os.exists(image.file) {
		return
	}
	@(static)
	count: int
	beside := fmt.tprintf("%s.%d-%d.tmp", image.file, os.get_pid(), sync.atomic_add(&count, 1))
	err := os.write_entire_file(beside, data, {.Read_User, .Write_User})
	if err == nil {
		err = place(beside, image.file)
	}
	if err != nil {
		os.remove(beside)
		return {}, fmt.aprintf("%s cannot be written: %v", image.file, err)
	}
	return
}

// image_kind is what sort of image it is, "" for none, and why it cannot be shown.
image_kind :: proc(data: []byte, allocator := context.allocator) -> (media, ending, problem: string) {
	media, ending = media_of(data)
	switch {
	case media == "":
		problem = "it is not a PNG, JPEG, GIF or WebP image"
	case len(data) > MAX_IMAGE:
		problem = fmt.aprintf("it has %d bytes, and an image can have %d at most", len(data), MAX_IMAGE, allocator = allocator)
	}
	return
}

// media_of goes by the first bytes: a name can say anything.
@(private)
media_of :: proc(data: []byte) -> (media, ending: string) {
	text := string(data)
	switch {
	case strings.has_prefix(text, "\x89PNG\r\n\x1a\n"):
		return "image/png", "png"
	case strings.has_prefix(text, "\xff\xd8\xff"):
		return "image/jpeg", "jpg"
	case strings.has_prefix(text, "GIF8"):
		return "image/gif", "gif"
	case len(text) >= 12 && text[:4] == "RIFF" && text[8:12] == "WEBP":
		return "image/webp", "webp"
	}
	return
}

// looked takes what the seat's evaluations showed since it was last asked.
looked :: proc(seat: ^Seat) -> []Image {
	sync.guard(&seat.lock)
	images := seat.looked[:]
	seat.looked = nil
	return images
}
