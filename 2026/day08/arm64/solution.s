// Day 8: Word Pass - ARM64 Assembly for macOS
//
// Step k appends reverse(S[k-1 .. 2k-2]) (0-based), so after k steps the
// string has L0 + k(k+1)/2 letters. A position p >= L0 lies in the block of
// the step k with L0 + k(k-1)/2 <= p, at offset o, and copies S[2k-2-o].
// That index is about 2*sqrt(2p), so a handful of hops reaches the seed
// even for p near 10^14. Nothing is ever materialised.
//
// Build: make        Run: make run   (reads ../input.txt)

.global _main
.align 4

.equ O_RDONLY, 0
.equ BUFFER_SIZE, 4096
.equ MAX_PASSWORD, 256

.section __TEXT,__cstring
input_path: .asciz "../input.txt"
out_fmt:    .asciz "Part %lld: %s\n"

.section __DATA,__bss
.align 3
buffer:   .space BUFFER_SIZE
password: .space MAX_PASSWORD + 1

.section __TEXT,__text

// x0 = 0-based position, x1 = seed, x2 = seed length  ->  w0 = letter
// Leaf; clobbers x3-x6, d0.
letter_at:
1:  cmp x0, x2
    b.lo 4f
    sub x3, x0, x2              // t = p - L0
    lsl x4, x3, #3
    add x4, x4, #1
    ucvtf d0, x4
    fsqrt d0, d0
    fcvtzu x4, d0
    add x4, x4, #1
    lsr x4, x4, #1              // k ~ (1 + sqrt(8t + 1)) / 2
2:  sub x5, x4, #1              // correct rounding downwards:
    mul x5, x5, x4
    lsr x5, x5, #1              // x5 = k(k-1)/2, block start
    cmp x5, x3
    b.ls 3f
    sub x4, x4, #1
    b 2b
3:  add x6, x5, x4              // ...and upwards: next block start
    cmp x6, x3
    b.hi 5f
    mov x5, x6
    add x4, x4, #1
    b 3b
5:  sub x3, x3, x5              // o = offset within step k's block
    lsl x0, x4, #1
    sub x0, x0, #2
    sub x0, x0, x3              // p = 2k - 2 - o
    b 1b
4:  ldrb w0, [x1, x0]
    ret

// x0 = ptr -> x0 = unsigned value, x1 = ptr past it (skips leading non-digits)
parse_uint:
    mov x1, x0
    mov x0, #0
    mov x3, #10
1:  ldrb w2, [x1]
    cbz w2, 3f
    sub w2, w2, #'0'
    cmp w2, #9
    b.ls 2f
    add x1, x1, #1
    b 1b
2:  madd x0, x0, x3, x2
    add x1, x1, #1
    ldrb w2, [x1]
    sub w2, w2, #'0'
    cmp w2, #9
    b.ls 2b
3:  ret

// x0 = part number, x1 = 1-based start, x2 = length, x3 = seed, x4 = seed length
print_password:
    stp x29, x30, [sp, #-64]!
    mov x29, sp
    stp x19, x20, [sp, #16]
    stp x21, x22, [sp, #32]
    stp x23, x24, [sp, #48]
    sub sp, sp, #16

    mov x19, x0
    sub x20, x1, #1             // 0-based position
    mov x21, x3
    mov x22, x4
    mov x23, #MAX_PASSWORD
    cmp x2, x23
    csel x23, x2, x23, lo
    add x23, x20, x23           // x23 = end position (exclusive)
    adrp x24, password@PAGE
    add x24, x24, password@PAGEOFF

1:  cmp x20, x23
    b.hs 2f
    mov x0, x20
    mov x1, x21
    mov x2, x22
    bl letter_at
    strb w0, [x24], #1
    add x20, x20, #1
    b 1b
2:  strb wzr, [x24]

    adrp x1, password@PAGE
    add x1, x1, password@PAGEOFF
    stp x19, x1, [sp]           // varargs go on the stack on Apple arm64
    adrp x0, out_fmt@PAGE
    add x0, x0, out_fmt@PAGEOFF
    bl _printf

    add sp, sp, #16
    ldp x23, x24, [sp, #48]
    ldp x21, x22, [sp, #32]
    ldp x19, x20, [sp, #16]
    ldp x29, x30, [sp], #64
    ret

_main:
    stp x29, x30, [sp, #-64]!
    mov x29, sp
    stp x19, x20, [sp, #16]
    stp x21, x22, [sp, #32]
    stp x23, x24, [sp, #48]

    adrp x0, input_path@PAGE
    add x0, x0, input_path@PAGEOFF
    mov w1, #O_RDONLY
    bl _open
    sxtw x19, w0
    tbnz x19, #63, fail

    adrp x20, buffer@PAGE
    add x20, x20, buffer@PAGEOFF
    mov x0, x19
    mov x1, x20
    mov x2, #BUFFER_SIZE - 1
    bl _read
    mov x21, x0
    mov x0, x19
    bl _close
    cmp x21, #0
    b.le fail
    strb wzr, [x20, x21]

    // "Seed: <letters>": skip past ':' and spaces, then take letters
    mov x0, x20
1:  ldrb w1, [x0], #1
    cbz w1, fail
    cmp w1, #':'
    b.ne 1b
2:  ldrb w1, [x0]
    cmp w1, #' '
    b.ne 3f
    add x0, x0, #1
    b 2b
3:  mov x19, x0                 // x19 = seed
4:  ldrb w1, [x0]
    cmp w1, #'a'
    b.lo 5f
    add x0, x0, #1
    b 4b
5:  sub x20, x0, x19            // x20 = seed length
    cbz x20, fail

    bl parse_uint               // "Password start: N"
    mov x21, x0
    mov x0, x1
    bl parse_uint               // "Password length: N"
    mov x22, x0

    mov x0, #1
    mov x1, x21
    mov x2, x22
    mov x3, x19
    mov x4, x20
    bl print_password

    mov x23, #0x4000            // 100000000000000 = 0x5AF3107A4000
    movk x23, #0x107A, lsl #16
    movk x23, #0x5AF3, lsl #32
    mov x0, #2
    add x1, x21, x23
    mov x2, x22
    mov x3, x19
    mov x4, x20
    bl print_password

    mov w0, #0
    b done
fail:
    mov w0, #1
done:
    ldp x23, x24, [sp, #48]
    ldp x21, x22, [sp, #32]
    ldp x19, x20, [sp, #16]
    ldp x29, x30, [sp], #64
    ret
