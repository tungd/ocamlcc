/* pal_ctx.S — low-level callee-saved context switch for Wren fibers. */
#if defined(__APPLE__)
#define CSYM(name) _##name
#else
#define CSYM(name) name
#endif

#if defined(__x86_64__)
#define X86_SAVE(reg, offset, frame) movq reg, offset(frame);
#define X86_LOAD(reg, offset, frame) movq offset(frame), reg;
#define X86_COMMON_REGS(op, frame, r12_offset, r13_offset, r14_offset, r15_offset) \
    op(%rbx, 0, frame) \
    op(%rbp, 8, frame) \
    op(%r12, r12_offset, frame) \
    op(%r13, r13_offset, frame) \
    op(%r14, r14_offset, frame) \
    op(%r15, r15_offset, frame)
#endif

#if defined(__aarch64__)
    .text
    .p2align 2
    .globl CSYM(pal_ctx_swap)
CSYM(pal_ctx_swap):
    /* x0 = PalContext *from, x1 = PalContext *to */
    stp x19, x20, [x0, #0]
    stp x21, x22, [x0, #16]
    stp x23, x24, [x0, #32]
    stp x25, x26, [x0, #48]
    stp x27, x28, [x0, #64]
    stp x29, x30, [x0, #80]
    mov x9, sp
    str x9, [x0, #96]
    stp d8,  d9,  [x0, #104]
    stp d10, d11, [x0, #120]
    stp d12, d13, [x0, #136]
    stp d14, d15, [x0, #152]

    ldp x19, x20, [x1, #0]
    ldp x21, x22, [x1, #16]
    ldp x23, x24, [x1, #32]
    ldp x25, x26, [x1, #48]
    ldp x27, x28, [x1, #64]
    ldp x29, x30, [x1, #80]
    ldr x9, [x1, #96]
    mov sp, x9
    ldp d8,  d9,  [x1, #104]
    ldp d10, d11, [x1, #120]
    ldp d12, d13, [x1, #136]
    ldp d14, d15, [x1, #152]
    ret

#elif defined(__x86_64__) && defined(_WIN32)
#define WIN_SAVE_XMM(reg, offset) movdqu reg, offset(%rcx);
#define WIN_LOAD_XMM(reg, offset) movdqu offset(%rdx), reg;
#define WIN_XMM(op) \
    op(%xmm6, 80) \
    op(%xmm7, 96) \
    op(%xmm8, 112) \
    op(%xmm9, 128) \
    op(%xmm10, 144) \
    op(%xmm11, 160) \
    op(%xmm12, 176) \
    op(%xmm13, 192) \
    op(%xmm14, 208) \
    op(%xmm15, 224)

    .text
    .p2align 4
    .globl CSYM(pal_ctx_swap)
CSYM(pal_ctx_swap):
    /* %rcx = PalContext *from, %rdx = PalContext *to (Win64 ABI).
       xmm6-xmm15 are callee-saved on Win64 and must survive the switch. */
    X86_COMMON_REGS(X86_SAVE, %rcx, 32, 40, 48, 56)
    movq %rdi, 16(%rcx)
    movq %rsi, 24(%rcx)
    leaq 8(%rsp), %rax
    movq %rax, 64(%rcx)
    movq 0(%rsp), %rax
    movq %rax, 72(%rcx)
    WIN_XMM(WIN_SAVE_XMM)

    WIN_XMM(WIN_LOAD_XMM)
    X86_COMMON_REGS(X86_LOAD, %rdx, 32, 40, 48, 56)
    movq 16(%rdx), %rdi
    movq 24(%rdx), %rsi
    movq 64(%rdx), %rsp
    movq 72(%rdx), %rax
    jmpq *%rax

#elif defined(__x86_64__)
    .text
    .p2align 4
    .globl CSYM(pal_ctx_swap)
CSYM(pal_ctx_swap):
    /* %rdi = PalContext *from, %rsi = PalContext *to */
    X86_COMMON_REGS(X86_SAVE, %rdi, 16, 24, 32, 40)
    leaq 8(%rsp), %rcx
    movq %rcx, 48(%rdi)
    movq 0(%rsp), %rcx
    movq %rcx, 56(%rdi)

    X86_COMMON_REGS(X86_LOAD, %rsi, 16, 24, 32, 40)
    movq 48(%rsi), %rsp
    movq 56(%rsi), %rcx
    jmpq *%rcx

#elif defined(__riscv) && (__riscv_xlen == 64)
#define RV_REGS(OP) \
    OP(int, s0, 0) \
    OP(int, s1, 8) \
    OP(int, s2, 16) \
    OP(int, s3, 24) \
    OP(int, s4, 32) \
    OP(int, s5, 40) \
    OP(int, s6, 48) \
    OP(int, s7, 56) \
    OP(int, s8, 64) \
    OP(int, s9, 72) \
    OP(int, s10, 80) \
    OP(int, s11, 88) \
    OP(int, ra, 96) \
    OP(int, sp, 104) \
    OP(float, fs0, 112) \
    OP(float, fs1, 120) \
    OP(float, fs2, 128) \
    OP(float, fs3, 136) \
    OP(float, fs4, 144) \
    OP(float, fs5, 152) \
    OP(float, fs6, 160) \
    OP(float, fs7, 168) \
    OP(float, fs8, 176) \
    OP(float, fs9, 184) \
    OP(float, fs10, 192) \
    OP(float, fs11, 200)
#define RV_SAVE_int sd
#define RV_SAVE_float fsd
#define RV_LOAD_int ld
#define RV_LOAD_float fld
#define RV_SAVE(kind, reg, offset) RV_SAVE_##kind reg, offset(a0);
#define RV_LOAD(kind, reg, offset) RV_LOAD_##kind reg, offset(a1);

    .text
    .p2align 2
    .globl CSYM(pal_ctx_swap)
CSYM(pal_ctx_swap):
    /* a0 = PalContext *from, a1 = PalContext *to */
    RV_REGS(RV_SAVE)
    RV_REGS(RV_LOAD)
    ret
#else
#error "pal_ctx_swap unsupported architecture"
#endif

#if defined(__linux__) && defined(__ELF__)
    .section .note.GNU-stack,"",@progbits
#endif
