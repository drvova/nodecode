package engine

import "../organism"
import "core:encoding/base64"
import "core:fmt"
import "core:os"

// An image is a file the organism keeps. A request carries the images of the
// turn that runs and no others: they are the dearest thing in a window.

Image :: organism.Image

// What an image weighs in tokens, near enough on every provider.
@(private)
IMAGE_TOKENS :: 1600

// Dialects whose results are text alone show a round's images behind it.
@(private)
IMAGES_ABOVE :: "[the images the results above speak of]"

// image_data is the file in base64, read as the request is made.
@(private)
image_data :: proc(image: Image) -> string {
	data, _ := os.read_entire_file(image.file, context.temp_allocator)
	return base64.encode(data, allocator = context.temp_allocator)
}

@(private)
data_url :: proc(image: Image) -> string {
	return fmt.tprintf("data:%s;base64,%s", image.media, image_data(image))
}

// round_images is what a round's results show, at the last of them.
@(private)
round_images :: proc(messages: []Message, i: int) -> []Image {
	if i + 1 < len(messages) && messages[i + 1].role == .Tool {
		return nil
	}
	first := i
	for first > 0 && messages[first - 1].role == .Tool {
		first -= 1
	}
	images := make([dynamic]Image, context.temp_allocator)
	for m in messages[first:i + 1] {
		append(&images, ..m.images)
	}
	return images[:]
}
