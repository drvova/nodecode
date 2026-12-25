package home

import "../http"
import "../sys"
import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:mem/virtual"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"

// The models.dev catalog: what is known of a model that the config does not
// say. It is one file in the cache, shared with the Lisp build. Reading never
// dials; keep_catalog and fetch_catalog do.

CATALOG_URL :: "https://models.dev/api.json"
CATALOG_AGE :: time.Hour
// How long after a fetch began before keep_catalog begins another.
CATALOG_RETRY :: 5 * time.Minute
@(private)
CATALOG_SILENCE :: 30 * time.Second
@(private)
MAX_CATALOG :: 64 * 1024 * 1024

Known :: enum {
	Unsaid,
	Yes,
	No,
}

// The rungs, weakest first. models.dev calls off "none".
EFFORTS := [?]string{"off", "minimal", "low", "medium", "high", "xhigh", "max"}

Model :: struct {
	id, name, family: string,
	window, output:   int,
	images, reasons:  Known,
	efforts:          []string,
	// It calls tools and answers in text alone, so it can run a turn.
	works:            bool,
	// Its seller's own list has it, which says little: others are asked first.
	bare:             bool,
	// The day it came out, as YYYY-MM-DD.
	released:         string,
	// How it is reached, where that is not as its seller's others are.
	npm, api, shape:  string,
	price:            Maybe(Price),
}

// Price is dollars for a million tokens. What costs more past some size of the
// prompt is not told apart.
Price :: struct {
	input, output, cache_read, cache_write: f64,
}

@(private)
Vendor :: struct {
	id, npm, api: string,
	name, doc:    string,
	// The variables its key and the blanks of its address are read from.
	env:          []string,
	models:       []Model,
	way:          Way,
}

@(private)
Catalog :: struct {
	arena:   virtual.Arena,
	size:    i64,
	at:      time.Time,
	// When the lists of listing.odin were last written.
	listed:  time.Time,
	// By id, in its order.
	vendors: []Vendor,
}

// Guards what follows. What is read under it is cloned before it is let go.
@(private)
catalog_lock: sync.Mutex
@(private)
catalog_read: Catalog
@(private)
catalog_fetched: time.Tick
@(private)
catalog_news: int

// catalog_count moves each time a fetch brought a catalog or another key was put
// to use, so whoever resolved a model before knows to do so again.
catalog_count :: proc() -> int {
	return sync.atomic_load(&catalog_news)
}

catalog_path :: proc(allocator := context.allocator) -> string {
	if said := os.get_env("NODECODE_MODELS_CATALOG", allocator); said != "" {
		return said
	}
	return fmt.aprintf("%s/nodecode/models.dev/api.json", cache_folder(), allocator = allocator)
}

@(private)
cache_folder :: proc() -> string {
	if said := os.get_env("XDG_CACHE_HOME", context.temp_allocator); said != "" {
		return said
	}
	return fmt.tprintf("%s/.cache", sys.own_home())
}

// catalog is the file as it is now, parsed again only when it changed. The
// caller holds the lock.
@(private)
catalog :: proc() -> ^Catalog {
	path := catalog_path(context.temp_allocator)
	info, err := os.stat(path, context.temp_allocator)
	if err != nil {
		return &catalog_read
	}
	listed := listings_changed()
	if info.size == catalog_read.size && info.modification_time == catalog_read.at && listed == catalog_read.listed {
		return &catalog_read
	}
	reading: virtual.Arena
	defer virtual.arena_destroy(&reading)
	scratch := virtual.arena_allocator(&reading)
	data, read_err := os.read_entire_file(path, scratch)
	root, ok := wire.parse(string(data), false, scratch)
	if read_err != nil || !ok || !wire.is_object(root) {
		// The last good reading stands.
		return &catalog_read
	}
	virtual.arena_destroy(&catalog_read.arena)
	catalog_read = {size = info.size, at = info.modification_time, listed = listed}
	context.allocator = virtual.arena_allocator(&catalog_read.arena)
	vendors := make([dynamic]Vendor, 0, len(wire.object(root)))
	for id, entry in wire.object(root) {
		append(&vendors, vendor_of(id, entry))
	}
	for k in KNOWN {
		if k.name != "" && k.id not_in wire.object(root) {
			append(&vendors, listed_vendor(k))
		}
	}
	for a in AGENTS {
		if a.id not_in wire.object(root) {
			append(&vendors, agent_vendor(a))
		}
	}
	slice.sort_by(vendors[:], proc(a, b: Vendor) -> bool {return a.id < b.id})
	catalog_read.vendors = vendors[:]
	return &catalog_read
}

@(private)
vendor_of :: proc(id: string, entry: wire.Value) -> (v: Vendor) {
	v.id = strings.clone(id)
	v.npm = strings.clone(wire.str(entry, "npm"))
	v.api = strings.clone(wire.str(entry, "api"))
	v.name, v.doc = strings.clone(wire.str(entry, "name")), strings.clone(wire.str(entry, "doc"))
	names := wire.array(entry, "env")
	v.env = make([]string, len(names))
	for name, i in names {
		v.env[i] = strings.clone(wire.str(name))
	}
	rows := make([dynamic]Model, 0, len(wire.object(entry, "models")))
	for model, row in wire.object(entry, "models") {
		append(&rows, model_of(model, row))
	}
	slice.sort_by(rows[:], proc(a, b: Model) -> bool {return a.id < b.id})
	v.models = rows[:]
	complete(&v)
	return
}

@(private)
model_of :: proc(id: string, row: wire.Value) -> (m: Model) {
	m.id = strings.clone(id)
	m.name = strings.clone(wire.str(row, "name"))
	m.family = strings.clone(wire.str(row, "family"))
	m.released = strings.clone(wire.str(row, "release_date"))
	limits := wire.at(row, "limit")
	for key in ([]string{"context", "input", "context_input"}) {
		if m.window = max(0, wire.integer(limits, key)); m.window > 0 {
			break
		}
	}
	m.output = max(0, wire.integer(limits, "output"))
	if inputs := wire.array(row, "modalities", "input"); len(inputs) > 0 {
		m.images = .No
		for kind in inputs {
			if wire.str(kind) == "image" {
				m.images = .Yes
			}
		}
	}
	if thinks, said := wire.at(row, "reasoning").(json.Boolean); said {
		m.reasons = .Yes if thinks else .No
	}
	m.efforts = effort_rungs(wire.array(row, "reasoning_options"))
	cost := wire.at(row, "cost")
	if input, found := wire.given(cost, "input"); found {
		asks := Price{input = wire.number(input), output = wire.number(cost, "output")}
		asks.cache_read, asks.cache_write = asks.input, asks.input
		if said, there := wire.given(cost, "cache_read"); there {
			asks.cache_read = wire.number(said)
		}
		if said, there := wire.given(cost, "cache_write"); there {
			asks.cache_write = wire.number(said)
		}
		m.price = asks
	}
	outputs := wire.array(row, "modalities", "output")
	m.npm, m.api = strings.clone(wire.str(row, "provider", "npm")), strings.clone(wire.str(row, "provider", "api"))
	m.shape = strings.clone(wire.str(row, "provider", "shape"))
	m.works = wire.at(row, "tool_call").(json.Boolean) or_else false
	for kind in outputs {
		m.works &= wire.str(kind) == "text"
	}
	return
}

// effort_rungs reads a ladder in models.dev's shape, weakest rung first.
@(private)
effort_rungs :: proc(options: []wire.Value) -> []string {
	named: [len(EFFORTS)]bool
	for option in options {
		if wire.str(option, "type") != "effort" {
			continue
		}
		for value in wire.array(option, "values") {
			rung := wire.str(value)
			for known, i in EFFORTS {
				named[i] |= rung == known || (i == 0 && rung == "none")
			}
		}
	}
	rungs := make([dynamic]string)
	for is_named, i in named {
		if is_named {
			append(&rungs, EFFORTS[i])
		}
	}
	return rungs[:]
}

@(private)
vendor :: proc(c: ^Catalog, id: string) -> ^Vendor {
	at, found := slice.binary_search_by(c.vendors, id, proc(v: Vendor, id: string) -> slice.Ordering {
		return slice.Ordering(strings.compare(v.id, id))
	})
	return &c.vendors[at] if found else nil
}

@(private)
model_row :: proc(v: ^Vendor, id: string) -> ^Model {
	if v == nil {
		return nil
	}
	at, found := slice.binary_search_by(v.models, id, proc(m: Model, id: string) -> slice.Ordering {
		return slice.Ordering(strings.compare(m.id, id))
	})
	return &v.models[at] if found else nil
}

// about is what the catalog says of a provider's model: the provider's own
// row, else the first other seller's. A relay may put a seller's name and a
// slash ahead of an id. The caller holds the lock.
@(private)
about :: proc(c: ^Catalog, provider, model: string) -> (row: ^Model, own: bool) {
	id := model
	for {
		mine := model_row(vendor(c, provider), id)
		if mine != nil && !mine.bare {
			return mine, true
		}
		for &v in c.vendors {
			if row = model_row(&v, id); row != nil && !row.bare {
				return row, false
			}
		}
		slash := strings.index_byte(id, '/')
		if slash < 0 {
			return mine, mine != nil
		}
		id = id[slash + 1:]
	}
}

// price_of is what a provider asks for a model or, where a relay puts a seller's
// name ahead of the id, what that seller does. Another's price says nothing.
price_of :: proc(provider, model: string) -> (price: Price, known: bool) {
	sync.guard(&catalog_lock)
	c := catalog()
	return asked_price(c, provider, model)
}

@(private)
asked_price :: proc(c: ^Catalog, provider, model: string) -> (price: Price, known: bool) {
	row := model_row(vendor(c, provider), model)
	if row == nil || row.price == nil {
		seller, _, id := strings.partition(model, "/")
		row = model_row(vendor(c, seller), id)
	}
	if row == nil {
		return
	}
	return row.price.?
}

// agreed is the ladder most sellers of a model publish; of two as common, the longer.
@(private)
agreed :: proc(c: ^Catalog, id: string) -> (rungs: []string) {
	best := 0
	for &v in c.vendors {
		row := model_row(&v, id)
		if row == nil || len(row.efforts) == 0 {
			continue
		}
		same := 0
		for &other in c.vendors {
			if its := model_row(&other, id); its != nil && slice.equal(its.efforts, row.efforts) {
				same += 1
			}
		}
		if score := same * 10 + len(row.efforts); score > best {
			best, rungs = score, row.efforts
		}
	}
	return
}

// keys_changed has every session read its key again before its next turn.
keys_changed :: proc() {
	sync.atomic_add(&catalog_news, 1)
}

// has_catalog says whether this machine ever got one.
has_catalog :: proc() -> bool {
	return os.exists(catalog_path(context.temp_allocator))
}

// keep_catalog fetches the catalog again behind the caller when it has aged.
keep_catalog :: proc() {
	info, err := os.stat(catalog_path(context.temp_allocator), context.temp_allocator)
	if err == nil && time.since(info.modification_time) < CATALOG_AGE {
		return
	}
	{
		sync.guard(&catalog_lock)
		if catalog_fetched != {} && time.tick_since(catalog_fetched) < CATALOG_RETRY {
			return
		}
		catalog_fetched = time.tick_now()
	}
	thread.create_and_start(proc() {
		// A catalog that cannot be fetched leaves the one there is.
		fetch_catalog()
		free_all(context.temp_allocator)
	}, self_cleanup = true)
}

// fetch_catalog downloads the catalog into its file and waits for it.
fetch_catalog :: proc() -> (problem: string) {
	{
		sync.guard(&catalog_lock)
		catalog_fetched = time.tick_now()
	}
	reply_to := context.allocator
	arena: virtual.Arena
	defer virtual.arena_destroy(&arena)
	context.allocator = virtual.arena_allocator(&arena)
	body := strings.builder_make()
	response := http.send({
		method = "GET", url = CATALOG_URL, idle = CATALOG_SILENCE, data = &body,
		headers = {{"Accept", "application/json"}, {"User-Agent", "nodecode-odin"}},
		on_body = proc(data: rawptr, piece: []byte) -> bool {
			b := (^strings.Builder)(data)
			strings.write_bytes(b, piece)
			return strings.builder_len(b^) <= MAX_CATALOG
		},
	})
	text := strings.to_string(body)
	switch {
	case response.failure != .None:
		return fmt.aprintf("the models.dev catalog cannot be fetched: %s", response.detail, allocator = reply_to)
	case response.status != 200:
		return fmt.aprintf("models.dev answered HTTP %d", response.status, allocator = reply_to)
	case !strings.has_prefix(strings.trim_space(text), "{") || len(text) > MAX_CATALOG:
		return strings.clone("models.dev answered with something that is not its catalog", reply_to)
	}
	context.allocator = reply_to
	if problem = write_private(catalog_path(context.temp_allocator), text); problem == "" {
		sync.atomic_add(&catalog_news, 1)
	}
	return
}
