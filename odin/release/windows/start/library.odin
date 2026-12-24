package start

foreign {
	DllMain :: proc "system" (instance: rawptr, reason: u32, reserved: rawptr) -> b32 ---
}

// Where the linker has a library start. Odin's DllMain sets its runtime up itself.
@(link_name = "_DllMainCRTStartup", linkage = "strong", require)
start_library :: proc "system" (instance: rawptr, reason: u32, reserved: rawptr) -> b32 {
	return DllMain(instance, reason, reserved)
}
