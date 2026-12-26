package home

import "core:slice"
import "core:strings"
import "core:sync"

// What the catalog answers of a name somebody else gave: a variable, an
// address, a protocol, a model.

// sold_by is the provider whose key a variable holds, empty for none.
sold_by :: proc(variable: string) -> string {
	sync.guard(&catalog_lock)
	first := ""
	for v in catalog().vendors {
		if slice.contains(v.env, variable) {
			// Several read one variable; its name says whose it is.
			if key_name(v.id) == variable {
				return strings.clone(v.id)
			}
			if first == "" {
				first = v.id
			}
		}
	}
	return strings.clone(first)
}

// sold_at is the provider at an address, empty for none.
sold_at :: proc(base: string) -> string {
	wanted := plain_address(base)
	if wanted == "" {
		return ""
	}
	sync.guard(&catalog_lock)
	for v in catalog().vendors {
		if plain_address(v.api) == wanted {
			return strings.clone(v.id)
		}
	}
	return ""
}

// plain_address is an address as two of them are compared.
plain_address :: proc(url: string) -> string {
	return strings.trim_right(strings.to_lower(strings.trim_space(url), context.temp_allocator), "/")
}

// is_sold says whether the catalog has the provider.
is_sold :: proc(id: string) -> bool {
	sync.guard(&catalog_lock)
	return vendor(catalog(), id) != nil
}

// address_of is where a provider is reached with nothing said of it, empty
// when it is not.
address_of :: proc(id: string) -> string {
	sync.guard(&catalog_lock)
	if v := vendor(catalog(), id); v != nil && v.api != "" {
		return strings.clone(v.api)
	}
	if d, ok := lane_named(id); ok {
		return LANES[d].endpoint
	}
	return ""
}

// protocol_of is the sdk a provider is spoken to with when nothing is said of
// it, empty when nodecode speaks none of its.
protocol_of :: proc(id: string) -> string {
	if d, ok := lane_named(id); ok {
		return LANES[d].name
	}
	sync.guard(&catalog_lock)
	if v := vendor(catalog(), id); v != nil {
		if d, ok := package_lane(v.npm); ok {
			return LANES[d].name
		}
	}
	return ""
}

// protocol_named is the sdk a word stands for: its name, or an npm package's.
protocol_named :: proc(word: string) -> string {
	for lane in LANES {
		if lane.name == word || slice.contains(lane.npm, word) {
			return lane.name
		}
	}
	return ""
}

// served_as is the id a provider sells a model under, empty when it does not.
// A single word, as `opus`, is the newest of those that carry it; and a name
// is the same with a seller ahead of it or dots for dashes.
served_as :: proc(id, name: string) -> string {
	sync.guard(&catalog_lock)
	v := vendor(catalog(), id)
	if v == nil {
		return ""
	}
	if model_row(v, name) != nil {
		return strings.clone(name)
	}
	word, _, _ := strings.partition(strings.to_lower(name, context.temp_allocator), "[")
	if is_word(word) {
		best: ^Model
		for &m in models_of(v) {
			if m.works && m.released != "" && slice.contains(strings.split(m.id, "-", context.temp_allocator), word) && (best == nil || m.released > best.released) {
				best = &m
			}
		}
		return strings.clone(best.id) if best != nil else ""
	}
	bare := bare_model(name)
	for m in models_of(v) {
		if bare_model(m.id) == bare {
			return strings.clone(m.id)
		}
	}
	return ""
}

@(private)
is_word :: proc(text: string) -> bool {
	for c in text {
		if c < 'a' || c > 'z' {
			return false
		}
	}
	return text != ""
}

// bare_model is a model's name as sellers' ids for it are compared.
bare_model :: proc(name: string) -> string {
	bare := name[strings.last_index_byte(name, '/') + 1:]
	if tail := strings.index_any(bare, "[@"); tail >= 0 {
		bare = bare[:tail]
	}
	dashed, _ := strings.replace_all(strings.to_lower(bare, context.temp_allocator), ".", "-", context.temp_allocator)
	return dashed
}
