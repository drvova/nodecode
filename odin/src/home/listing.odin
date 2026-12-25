package home

import "../http"
import "../wire"
import "base:runtime"
import "core:encoding/json"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"

// The models of the providers that models.dev does not have, as each of them
// lists its own: one file a provider, in the cache beside the catalog.

LISTING_AGE :: 24 * time.Hour

@(private)
listing_folder :: proc() -> string {
	return fmt.tprintf("%s/nodecode/models", cache_folder())
}

@(private)
listing_file :: proc(id: string) -> string {
	return fmt.tprintf("%s/%s.json", listing_folder(), id)
}

// listings_changed is when one was last written: that puts a name in the folder.
@(private)
listings_changed :: proc() -> (at: time.Time) {
	if info, err := os.stat(listing_folder(), context.temp_allocator); err == nil {
		at = info.modification_time
	}
	return
}

@(private)
listed_vendor :: proc(k: Known_Vendor) -> (v: Vendor) {
	v.id, v.name, v.doc, v.npm, v.api = k.id, k.name, k.page, k.npm, k.api
	rows := make([dynamic]Model)
	for id in k.models {
		append(&rows, Model{id = id, works = true, bare = true})
	}
	if data, err := os.read_entire_file(listing_file(k.id), context.temp_allocator); err == nil {
		root, _ := wire.parse(string(data), false, context.temp_allocator)
		for row in wire.array(root, "data") {
			if id := wire.str(row, "id"); id != "" {
				append(&rows, listed_model(id, row))
			}
		}
	}
	slice.sort_by(rows[:], proc(a, b: Model) -> bool {return a.id < b.id})
	v.models = rows[:]
	complete(&v)
	return
}

// listed_model reads a row of a list of models. Beside the id nothing in it is
// agreed on: a model is taken to run a turn unless its row says otherwise.
@(private)
listed_model :: proc(id: string, row: wire.Value) -> (m: Model) {
	m.id, m.bare, m.works = strings.clone(id), true, true
	m.name = strings.clone(first_set(wire.str(row, "display_name"), wire.str(row, "name")))
	for key in ([]string{"context_length", "context_window", "max_model_len", "max_input_tokens"}) {
		if m.window = max(0, wire.integer(row, key)); m.window > 0 {
			break
		}
	}
	for outputs in ([][]wire.Value{wire.array(row, "output_modalities"), wire.array(row, "architecture", "output_modalities")}) {
		for kind in outputs {
			m.works &= wire.str(kind) == "text"
		}
	}
	for flag in ([]wire.Value{wire.at(row, "supports_tools"), wire.at(row, "supports_function_calling"), wire.at(row, "capabilities", "tool_calling")}) {
		if can, said := flag.(json.Boolean); said {
			m.works &= bool(can)
		}
	}
	if takes := wire.array(row, "supported_parameters"); len(takes) > 0 {
		tools := false
		for name in takes {
			tools |= wire.str(name) == "tools"
		}
		m.works &= tools
	}
	for word in ([]string{wire.str(row, "type"), wire.str(row, "modality"), wire.str(row, "category"), id}) {
		lower := strings.to_lower(word, context.temp_allocator)
		for other in ([]string{"embed", "rerank", "image", "video", "music", "audio", "transcri", "whisper", "tts", "decision", "moderation"}) {
			m.works &= !strings.contains(lower, other)
		}
	}
	if wire.str(row, "protocol") == "responses" {
		m.shape = "responses"
	}
	return
}

// fetch_listing asks a provider for its models. Only the status tells whether
// it did: 0 is that nothing answered.
@(private)
fetch_listing :: proc(p: Provider) -> (status: int, text: string) {
	base := strings.trim_suffix(p.endpoint, LANES[p.dialect].path)
	address := fmt.tprintf("%s/v1/models" if p.dialect == .Xai else "%s/models", base)
	headers := make([dynamic]http.Header, context.temp_allocator)
	append(&headers, http.Header{"Accept", "application/json"}, http.Header{"User-Agent", "nodecode-odin"})
	url, refusal := authorize(p, address, "", &headers, method = "GET")
	if refusal.why != "" {
		return refusal.status, ""
	}
	body := strings.builder_make(context.temp_allocator)
	response := http.send({
		method = "GET", url = url, headers = headers[:], idle = 10 * time.Second, proxy = p.proxy, data = &body,
		on_body = proc(data: rawptr, piece: []byte) -> bool {
			b := (^strings.Builder)(data)
			strings.write_bytes(b, piece)
			return strings.builder_len(b^) <= MAX_CATALOG
		},
	})
	if response.failure != .None {
		return 0, ""
	}
	return response.status, strings.to_string(body)
}

@(private)
keep_listing :: proc(id, text: string) {
	k := known_vendor(id)
	if k == nil || k.name == "" || k.models != nil {
		return
	}
	if root, ok := wire.parse(text, false, context.temp_allocator); !ok || len(wire.array(root, "data")) == 0 {
		return
	}
	keep_list(id, text)
}

@(private)
keep_list :: proc(id, text: string) {
	if had, err := os.read_entire_file(listing_file(id), context.temp_allocator); err == nil && string(had) == text {
		return
	}
	// One that cannot be kept is asked for again.
	if write_private(listing_file(id), text) == "" {
		keys_changed()
	}
}

@(private)
listing_lock: sync.Mutex
// When each was last asked for, so that one that does not answer is let be.
@(private)
listing_tried: map[string]time.Tick

// keep_listings has the lists of the providers there is a key for. What was never
// fetched is waited for; what has aged is fetched behind the caller.
keep_listings :: proc(home: Home) {
	aged := false
	for k in KNOWN {
		if k.name == "" || k.models != nil {
			continue
		}
		info, err := os.stat(listing_file(k.id), context.temp_allocator)
		if err == nil && time.since(info.modification_time) < LISTING_AGE {
			continue
		}
		if err == nil {
			aged = true
			continue
		}
		renew_listing(home, k.id)
	}
	if !aged {
		return
	}
	root := new_clone(strings.clone(home.root, runtime.heap_allocator()), runtime.heap_allocator())
	thread.create_and_start_with_poly_data(root, proc(root: ^string) {
		context.allocator = context.temp_allocator
		defer free_all(context.temp_allocator)
		if h, problem := open(root^); problem == "" {
			for k in KNOWN {
				if k.name == "" || k.models != nil {
					continue
				}
				if info, err := os.stat(listing_file(k.id), context.temp_allocator); err == nil && time.since(info.modification_time) >= LISTING_AGE {
					renew_listing(h, k.id)
				}
			}
		}
		delete(root^, runtime.heap_allocator())
		free(root, runtime.heap_allocator())
	}, self_cleanup = true)
}

@(private)
renew_listing :: proc(home: Home, id: string) {
	context.allocator = context.temp_allocator
	p, problem := described(home, id, "any", true)
	if problem != "" {
		return
	}
	if p.key, problem = credential(home, p, true); problem != "" || p.key == NO_KEY {
		return
	}
	{
		sync.guard(&listing_lock)
		if tried, there := listing_tried[id]; there && time.tick_since(tried) < CATALOG_RETRY {
			return
		}
		// Every id is one of KNOWN's.
		if listing_tried == nil {
			listing_tried = make(map[string]time.Tick, allocator = runtime.heap_allocator())
		}
		listing_tried[known_vendor(id).id] = time.tick_now()
	}
	if status, text := fetch_listing(p); status == 200 {
		keep_listing(id, text)
	}
}
