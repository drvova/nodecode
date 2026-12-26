package main

import "../client"
import "../gateway"
import "../home"
import "../release"
import "../service"
import "../store"
import "../sys"
import "core:fmt"
import "core:os"
import "core:time"

@(private)
serving: ^gateway.Gateway

// serve is the organism's process. A client that starts one reads a single line
// from its stdout: ready, busy PID, or why it cannot be.
@(private)
serve :: proc(h: home.Home, while_used, ephemeral: bool) {
	log, problem := gateway.open_log(h, ephemeral)
	if problem != "" {
		refuse(while_used, problem)
	}
	waited := false
	for {
		holder, ok := store.own(log)
		if ok {
			break
		}
		if while_used {
			told(fmt.tprintf("busy %d", holder))
			sys.exit(0)
		}
		if !waited {
			fmt.eprintfln("nodecode: process %d serves %s; this one takes over when it ends", holder, h.root)
			waited = true
			service.notify(fmt.tprintf("READY=1\nSTATUS=waiting for process %d", holder))
		}
		service.notify("WATCHDOG=1")
		time.sleep(200 * time.Millisecond)
	}
	// Its first client's end, before anything that is started can inherit it.
	socket: sys.FD = sys.NONE
	if while_used {
		socket = sys.take_input()
	}
	if waited {
		// Ready already, so the limit on a start is not on this one.
		service.notify(fmt.tprintf("STATUS=starting\nWATCHDOG_USEC=%d", service.STARTING * 1_000_000))
	}
	if serving, problem = gateway.create(VERSION, h, log, ephemeral, tell_building if while_used else nil); problem == "" {
		serving.while_used = while_used
		// A unit's command names the program by way of the install's `current`.
		path, _ := release.program()
		serving.follows = os.get_env("NOTIFY_SOCKET", context.temp_allocator) != "" && os.args[0] == path
		if !ephemeral {
			problem = gateway.listen(serving)
		}
	}
	if problem != "" {
		refuse(while_used, problem)
	}
	sys.on_signal({.Interrupt, .End}, proc "c" () {
		gateway.stop(serving)
	})
	if while_used {
		told("ready")
	} else {
		if serving.warning != "" {
			fmt.eprintfln("nodecode: %s", serving.warning)
		}
		fmt.printfln("nodecode-odin %s serves %s", VERSION, h.root)
		gateway.take_up(serving)
	}
	if socket != sys.NONE {
		gateway.adopt(serving, socket)
	}
	service.notify(fmt.tprintf("READY=1\nSTATUS=serving\nWATCHDOG_USEC=%d", service.WATCHDOG * 1_000_000))
	gateway.serve(serving, alive = proc() {service.notify("WATCHDOG=1")})
	// Evaluated code may still run, on threads that nothing can end.
	sys.exit(0)
}

// tell_building is for the client that waits for this start, ahead of what it is told.
@(private)
tell_building :: proc(cell: string) {
	sys.write_all(sys.STDOUT, fmt.tprintf("%s%s\n", client.BUILDING, cell))
}

@(private)
refuse :: proc(while_used: bool, problem: string) -> ! {
	if while_used {
		told(problem)
		sys.exit(1)
	}
	quit(1, "%s", problem)
}

// told answers the client that started this process, and lets its pipe go.
@(private)
told :: proc(text: string) {
	sys.write_all(sys.STDOUT, text)
	sys.let_output_go()
}
