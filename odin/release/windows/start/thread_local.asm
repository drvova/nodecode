; What the system goes by to give each thread its own of what is thread-local. In
; assembly, as Odin has no constant with an address in it, and the system reads this
; ahead of any code.
bits 64
default rel

global _tls_index
global _tls_used

section .data
; Which of a thread's blocks is this library's; the system writes it.
_tls_index: dd 0

; The linker sorts what is thread-local between these two by the part after $.
section .tls data align=16
tls_start: dq 0
section .tls$ZZZ data align=8
tls_end: dq 0

; By this name the linker tells the system of them.
section .rdata rdata align=8
_tls_used:
	dq tls_start
	dq tls_end
	dq _tls_index
	dq no_callbacks
	dd 0
	dd 0
no_callbacks: dq 0
