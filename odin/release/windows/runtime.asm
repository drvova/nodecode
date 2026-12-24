; What a library that Odin compiles for Windows needs of Microsoft's static C
; runtime, beside the functions that the system's ucrtbase.dll has. libraries.odin
; packs both as libcmt.lib. Only for libraries: a program would need its own start.
bits 64
default rel

global _DllMainCRTStartup
global __chkstk
global _fltused
global _tls_index
global _tls_used
extern DllMain

section .text
; Where the linker has a library start. Odin's DllMain sets its runtime up itself.
_DllMainCRTStartup:
	jmp DllMain

; Called ahead of a stack frame of more than a page, whose size is in rax: touches
; each page in turn, as the system maps only the next one. Changes no register.
__chkstk:
	push rcx
	push rax
	lea rcx, [rsp + 24]
.page:
	cmp rax, 0x1000
	jb .last
	sub rcx, 0x1000
	test [rcx], cl
	sub rax, 0x1000
	jmp .page
.last:
	sub rcx, rax
	test [rcx], cl
	pop rax
	pop rcx
	ret

section .data
; Named by whatever computes with floats.
_fltused: dd 0x9875
; Which of a thread's blocks is this library's; the system writes it.
_tls_index: dd 0

; The linker sorts what is thread-local between these two by the part after $.
section .tls data align=16
tls_start: dq 0
section .tls$ZZZ data align=8
tls_end: dq 0

; By this name the linker tells the system of them, and that gives each thread its own.
section .rdata rdata align=8
_tls_used:
	dq tls_start
	dq tls_end
	dq _tls_index
	dq no_callbacks
	dd 0
	dd 0
no_callbacks: dq 0
