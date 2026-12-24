; Where Odin has a console program start: hands its arguments to Odin's wmain, and
; ends with what that returns.
bits 64
default rel

global wmainCRTStartup
extern _set_app_type
extern _configure_wide_argv
extern _initialize_wide_environment
extern __p___argc
extern __p___wargv
extern wmain
extern exit

section .text
wmainCRTStartup:
	; Room that each call may use, and the stack on 16 bytes.
	sub rsp, 40
	mov ecx, 1 ; _crt_console_app
	call _set_app_type
	mov ecx, 1 ; _crt_argv_unexpanded_arguments: a * stays one
	call _configure_wide_argv
	call _initialize_wide_environment
	call __p___argc
	mov ebx, [rax]
	call __p___wargv
	mov rdx, [rax]
	mov ecx, ebx
	call wmain
	mov ecx, eax
	call exit
