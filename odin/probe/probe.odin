package probe
import "../src/http"
import "core:fmt"
import "core:os"
import "core:time"
main :: proc() {
	for url in os.args[1:] {
		for _ in 0 ..< 2 {
			started := time.tick_now()
			r := http.send({method = "GET", url = url, idle = 20 * time.Second, on_body = proc(data: rawptr, piece: []byte) -> bool {return false}})
			fmt.println(url, "status", r.status, r.failure, r.detail, time.tick_since(started))
		}
	}
}
