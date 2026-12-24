; Odin's wmain by a name that Odin code may call it by: its own it keeps to itself.
bits 64

global odin_main
extern wmain

section .text
odin_main:
	jmp wmain
