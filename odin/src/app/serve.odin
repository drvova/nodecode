package main

import "../gateway"
import "../home"
import "../store"
import "core:fmt"
import "core:sys/posix"
import "core:time"

@(private)
serving: ^gateway.Gateway

// serve is the organism's process. A client that starts one reads a single line
// from its stdout: ready, busy PID, or why it cannot be.
@(private)
serve :: proc(h: home.Home, options: Options) {
	log, problem := gateway.open_log(h, options.ephemeral)
	if problem != "" {
		refuse(options, problem)
	}
	waited := false
	for {
		holder, ok := store.own(log)
		if ok {
			break
		}
		if options.while_used {
			told(fmt.tprintf("busy %d", holder))
			posix._exit(0)
		}
		if !waited {
			fmt.eprintfln("nodecode: process %d serves %s; this one takes over when it ends", holder, h.root)
			waited = true
		}
		time.sleep(200 * time.Millisecond)
	}
	// Its client's end, before anything that is started can inherit it.
	socket: posix.FD = -1
	if options.ephemeral {
		socket = posix.dup(posix.STDIN_FILENO)
		posix.fcntl(socket, .SETFD, posix.FD_CLOEXEC)
		nowhere := posix.open("/dev/null", {.RDWR})
		posix.dup2(nowhere, posix.STDIN_FILENO)
		posix.close(nowhere)
	}
	if serving, problem = gateway.create(options.profile, VERSION, h, log, options.ephemeral); problem == "" && !options.ephemeral {
		problem = gateway.listen(serving)
	}
	if problem != "" {
		refuse(options, problem)
	}
	action: posix.sigaction_t
	action.sa_handler = proc "c" (signal: posix.Signal) {
		gateway.stop(serving)
	}
	action.sa_flags = {.RESTART}
	for signal in ([]posix.Signal{.SIGINT, .SIGTERM, .SIGHUP}) {
		posix.sigaction(signal, &action, nil)
	}
	if options.while_used {
		told("ready")
	} else {
		if serving.warning != "" {
			fmt.eprintfln("nodecode: %s", serving.warning)
		}
		fmt.printfln("nodecode-odin %s serves %s", VERSION, h.root)
		gateway.take_up(serving)
	}
	if socket != -1 {
		gateway.adopt(serving, socket)
	}
	gateway.serve(serving, options.while_used)
	// Evaluated code may still run, on threads that nothing can end.
	posix._exit(0)
}

@(private)
refuse :: proc(options: Options, problem: string) -> ! {
	if options.while_used {
		told(problem)
		posix._exit(1)
	}
	quit(1, "%s", problem)
}

// told answers the client that started this process, and lets its pipe go.
@(private)
told :: proc(text: string) {
	gateway.write_all(posix.STDOUT_FILENO, text)
	nowhere := posix.open("/dev/null", {.RDWR})
	posix.dup2(nowhere, posix.STDOUT_FILENO)
	posix.close(nowhere)
}
