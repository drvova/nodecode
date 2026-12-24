package home

import "core:os"

// account_url is the service a person signs in to.
account_url :: proc() -> string {
	// Set by the end-to-end test, whose service is on this machine.
	service := os.get_env("NODECODE_ACCOUNT_URL", context.allocator)
	return service if service != "" else "https://nodecode.ai"
}
