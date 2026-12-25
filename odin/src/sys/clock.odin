package sys

import "base:runtime"
import "core:sync"
import "core:time"
import "core:time/datetime"
import "core:time/timezone"

@(private = "file")
region: ^datetime.TZ_Region
@(private = "file")
region_read: sync.Once

// local_clock is a moment as a clock on this machine shows it.
local_clock :: proc(moment: time.Time) -> (local: datetime.DateTime) {
	utc, ok := time.time_to_datetime(moment)
	sync.once_do(&region_read, proc() {
		region, _ = timezone.region_load("local", runtime.heap_allocator())
	})
	local = utc
	if ok && region != nil {
		local, _ = timezone.datetime_to_tz(utc, region)
	}
	return
}
