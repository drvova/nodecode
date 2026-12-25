package cron

import "core:time/datetime"

// zone_missed is for where the library finds no zone of the system's; here it asks the registry.
@(private)
zone_missed :: proc() -> (zone: ^datetime.TZ_Region, loaded: bool) {
	return
}
