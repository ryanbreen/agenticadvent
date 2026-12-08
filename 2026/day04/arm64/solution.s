// Day 4: Perilous Pier - ARM64 Assembly for macOS
// Each barcode's cost is its smallest period p: every residue class mod p
// must agree on its known colours ('?' matches anything).
// Part 1 sums that over the lines; part 2 joins the lines and solves once.

.global _main
.align 4

.equ O_RDONLY, 0
.equ BUFFER_SIZE, 65536

.section __DATA,__data
input_path: .asciz "../input.txt"
part1_fmt:  .asciz "Part 1: %lld\n"
part2_fmt:  .asciz "Part 2: %lld\n"

.section __DATA,__bss
.align 4
buffer: .space BUFFER_SIZE
slots:  .space BUFFER_SIZE          // colour claimed by each residue class

.section __TEXT,__text

_main:
    stp x29, x30, [sp, #-64]!
    mov x29, sp
    stp x19, x20, [sp, #16]
    stp x21, x22, [sp, #32]
    stp x23, x24, [sp, #48]
    sub sp, sp, #16                 // printf vararg slot

    adrp x0, input_path@PAGE
    add x0, x0, input_path@PAGEOFF
    mov w1, #O_RDONLY
    bl _open
    sxtw x19, w0
    tbnz x19, #63, Lexit_error

    adrp x20, buffer@PAGE
    add x20, x20, buffer@PAGEOFF
    mov x0, x19
    mov x1, x20
    mov x2, #BUFFER_SIZE
    bl _read
    mov x21, x0
    mov x0, x19
    bl _close
    cmp x21, #0
    b.le Lexit_error
    add x21, x20, x21               // x21 = end of input

    // Walk the lines: solve each for part 1, then slide it down over the
    // newlines so the buffer ends up holding the joined barcode for part 2.
    mov x22, x20                    // read cursor
    mov x23, x20                    // write cursor (joined barcode)
    mov x24, #0                     // part 1 total
Lline:
    cmp x22, x21
    b.hs Llines_done
    mov x19, x22                    // line start
Lfind_eol:
    ldrb w0, [x22]
    cmp w0, #'\n'
    b.eq Lgot_line
    add x22, x22, #1
    cmp x22, x21
    b.lo Lfind_eol
Lgot_line:
    subs x1, x22, x19               // line length
    b.eq Lnext_line
    mov x0, x19
    bl min_period
    add x24, x24, x0
Lcopy:
    ldrb w0, [x19], #1
    strb w0, [x23], #1
    cmp x19, x22
    b.lo Lcopy
Lnext_line:
    add x22, x22, #1
    b Lline

Llines_done:
    str x24, [sp]
    adrp x0, part1_fmt@PAGE
    add x0, x0, part1_fmt@PAGEOFF
    bl _printf

    mov x0, x20
    sub x1, x23, x20
    bl min_period
    str x0, [sp]
    adrp x0, part2_fmt@PAGE
    add x0, x0, part2_fmt@PAGEOFF
    bl _printf

    mov w0, #0
    b Lreturn
Lexit_error:
    mov w0, #1
Lreturn:
    add sp, sp, #16
    ldp x23, x24, [sp, #48]
    ldp x21, x22, [sp, #32]
    ldp x19, x20, [sp, #16]
    ldp x29, x30, [sp], #64
    ret

// min_period(x0 = barcode, x1 = length) -> x0 = smallest consistent period.
// Tries p = 1, 2, ... and bails out of each candidate at its first conflict.
// Leaf routine: clobbers x2-x7 only.
min_period:
    adrp x2, slots@PAGE
    add x2, x2, slots@PAGEOFF
    mov x3, #1                      // candidate period p
Ltry_period:
    mov x4, #0
Lclear:
    strb wzr, [x2, x4]
    add x4, x4, #1
    cmp x4, x3
    b.lo Lclear
    mov x4, #0                      // i
    mov x5, #0                      // r = i mod p
Lscan:
    cmp x4, x1
    b.hs Lperiod_found
    ldrb w6, [x0, x4]
    cmp w6, #'?'
    b.eq Ladvance
    ldrb w7, [x2, x5]
    cbz w7, Lclaim
    cmp w7, w6
    b.ne Lconflict
    b Ladvance
Lclaim:
    strb w6, [x2, x5]
Ladvance:
    add x4, x4, #1
    add x5, x5, #1
    cmp x5, x3
    csel x5, xzr, x5, eq
    b Lscan
Lconflict:
    add x3, x3, #1
    b Ltry_period
Lperiod_found:
    mov x0, x3
    ret
