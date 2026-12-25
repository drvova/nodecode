package cron

import "core:os"
import "core:time/datetime"
import "core:time/timezone"

// zone_missed is the system's zone where the library finds none: /etc/localtime is a
// copy and no link, or links to a name of three parts.
@(private)
zone_missed :: proc() -> (zone: ^datetime.TZ_Region, loaded: bool) {
	if os.get_env("TZ", context.temp_allocator) != "" {
		return
	}
	data, err := os.read_entire_file("/etc/localtime", context.temp_allocator)
	if err != nil {
		return
	}
	return timezone.region_load_from_buffer(data, "local", context.temp_allocator)
}
