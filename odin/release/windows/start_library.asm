; Where the linker has a library start. Odin's DllMain sets its runtime up itself.
bits 64
default rel

global _DllMainCRTStartup
extern DllMain

section .text
_DllMainCRTStartup:
	jmp DllMain
