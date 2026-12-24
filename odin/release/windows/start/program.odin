package start

@(default_calling_convention = "c")
foreign {
	_set_app_type :: proc(type: i32) ---
	_configure_wide_argv :: proc(mode: i32) -> i32 ---
	_initialize_wide_environment :: proc() -> i32 ---
	__p___argc :: proc() -> ^i32 ---
	__p___wargv :: proc() -> ^[^]cstring16 ---
	exit :: proc(code: i32) -> ! ---

	// In main.asm.
	odin_main :: proc(count: i32, arguments: [^]cstring16) -> i32 ---
}

CONSOLE_APP :: 1
// A * stays one.
UNEXPANDED_ARGUMENTS :: 1

// Where Odin has a console program start: hands its arguments to Odin's wmain, and
// ends with what that returns.
@(link_name = "wmainCRTStartup", linkage = "strong", require)
start_program :: proc "c" () {
	_set_app_type(CONSOLE_APP)
	_configure_wide_argv(UNEXPANDED_ARGUMENTS)
	_initialize_wide_environment()
	exit(odin_main(__p___argc()^, __p___wargv()^))
}
