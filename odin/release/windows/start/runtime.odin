// What Odin's compiler for Windows needs of Microsoft's static C runtime, beside the
// functions that the system's ucrtbase.dll has. libraries.odin builds each file here
// by itself and packs them as libcmt.lib, of which the linker takes those that have a
// name it is looking for.
package start

// Named by whatever computes with floats.
@(link_name = "_fltused", linkage = "strong", require)
floats_used: i32 = 0x9875

// Called ahead of a stack frame of more than a page, whose size is in rax: touches
// each page in turn, as the system maps only the next one. Changes no register, which
// no calling convention promises, so the procedure is naked and its body is this.
touch_pages :: asm() -> ! [#volatile, #preserve %rcx, #preserve %rax, #align_stack] {
	push %rcx
	push %rax
	lea %rcx, [%rsp + 24]
.page:
	cmp %rax, 0x1000
	jb .last
	sub %rcx, 0x1000
	test [%rcx], %cl
	sub %rax, 0x1000
	jmp .page
.last:
	sub %rcx, %rax
	test [%rcx], %cl
	pop %rax
	pop %rcx
	ret
}

@(link_name = "__chkstk", linkage = "strong", require)
check_stack :: proc "naked" () {
	touch_pages()
}
