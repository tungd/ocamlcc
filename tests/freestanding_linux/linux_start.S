/* Linux enters with argc, argv, envp and auxv on the original stack. */
	.text
	.globl _start
	.type _start, %function
_start:
#if defined(__aarch64__)
	mov x0, sp
	bl ocamlcc_linux_start
	brk #0
#elif defined(__x86_64__)
	mov %rsp, %rdi
	and $-16, %rsp
	call ocamlcc_linux_start
	ud2
#endif
	.size _start, .-_start
	.section .note.GNU-stack,"",%progbits
