// Day 11: Sprawling Warehouse - ARM64 Assembly for macOS
//
// Part 1 runs the accumulator program on item 2026.
// Part 2 counts preimages of 2026. Every instruction moves a range of values
// by a slope of +1 or -1, so the number of inputs reaching each acc value is a
// step function. We push that function through the program: split it at the
// condition's threshold, shift or reflect the affected side, and sum the two
// sides back together. Breakpoints grow by at most a few per instruction.
//
// A step function is an array of (pos, count) pairs sorted by pos: count holds
// for pos <= v < next pos. The first pair always has pos = NEG_INF.

.global _main
.align 4

.equ O_RDONLY, 0
.equ INPUT_SIZE, 65536
.equ MAX_INSTRS, 1024
.equ INSTR_SIZE, 24              // X, threshold, flags
.equ MAX_STEPS, 4096
.equ STEP_BYTES, MAX_STEPS * 16
.equ ITEM, 2026

.equ REFLECT_BIT, 0              // acc = X - acc (otherwise acc = acc + X)
.equ COND_BIT, 1                 // has an "if" clause
.equ UPPER_BIT, 2                // affects acc >= t (otherwise acc < t)
.equ F_REFLECT, 1 << REFLECT_BIT
.equ F_COND, 1 << COND_BIT
.equ F_UPPER, 1 << UPPER_BIT

.equ NEG_INF, 0x8000000000000000
.equ POS_INF, 0x7fffffffffffffff

.section __TEXT,__cstring
input_path: .asciz "../input.txt"
part1_fmt:  .asciz "Part 1: %lld\n"
part2_fmt:  .asciz "Part 2: %lld\n"

.section __DATA,__bss
.align 4
input:   .space INPUT_SIZE
program: .space MAX_INSTRS * INSTR_SIZE
func_f:  .space STEP_BYTES
func_t:  .space STEP_BYTES
func_l:  .space STEP_BYTES
func_r:  .space STEP_BYTES

.section __TEXT,__text

// x0 = text, x1 = length, x2 = program buffer -> x0 = end of program
// Each instruction is stored as X, t, flags. The condition "acc < Y" becomes
// t = Y, and "acc > Y" becomes t = Y + 1 with F_UPPER, so both test against t.
_parse:
    stp x29, x30, [sp, #-64]!
    mov x29, sp
    stp x19, x20, [sp, #16]
    stp x21, x22, [sp, #32]
    stp x23, x24, [sp, #48]
    mov x19, x0
    add x20, x0, x1
    mov x21, x2
Lparse_next:
    cmp x19, x20
    b.hs Lparse_done
    ldrb w0, [x19]
    cmp w0, #'a'
    b.eq Lparse_instr
    add x19, x19, #1
    b Lparse_next
Lparse_instr:
    ldrb w0, [x19, #6]           // first char after "acc = "
    cmp w0, #'a'
    b.ne Lparse_reflect
    add x0, x19, #12             // past "acc = acc + "
    bl _parse_int
    mov x22, #0
    b Lparse_cond
Lparse_reflect:
    add x0, x19, #6
    bl _parse_int
    add x1, x1, #6               // past " - acc"
    mov x22, #F_REFLECT
Lparse_cond:
    mov x23, x0
    mov x19, x1
    mov x0, #0
    ldrb w1, [x19]
    cmp w1, #' '
    b.ne Lparse_store
    ldrb w1, [x19, #8]           // '<' or '>' in " if acc < Y"
    mov x2, #(F_COND | F_UPPER)
    mov x3, #F_COND
    cmp w1, #'>'
    csel x2, x2, x3, eq
    orr x22, x22, x2
    add x0, x19, #10
    bl _parse_int
    mov x19, x1
    tst x22, #F_UPPER
    cinc x0, x0, ne
Lparse_store:
    str x22, [x21, #16]
    stp x23, x0, [x21], #INSTR_SIZE
    b Lparse_next
Lparse_done:
    mov x0, x21
    ldp x23, x24, [sp, #48]
    ldp x21, x22, [sp, #32]
    ldp x19, x20, [sp, #16]
    ldp x29, x30, [sp], #64
    ret

// x0 = text -> x0 = signed value, x1 = first byte after the digits
_parse_int:
    mov x1, x0
    ldrb w2, [x1]
    cmp w2, #'-'
    cset x3, eq
    add x1, x1, x3
    mov x0, #0
    mov x4, #10
1:  ldrb w2, [x1]
    sub w2, w2, #'0'
    cmp w2, #9
    b.hi 2f
    madd x0, x0, x4, x2
    add x1, x1, #1
    b 1b
2:  cbz x3, 3f
    neg x0, x0
3:  ret

// x0 = src, x1 = n, x2 = t, x3 = L, x4 = R -> x0 = nL, x1 = nR
// L keeps the counts below t, R keeps the counts at or above t.
_split:
    add x5, x0, x1, lsl #4
    mov x6, x3
    mov x7, #0                   // count in force at t
1:  cmp x0, x5
    b.hs 2f
    ldp x8, x9, [x0]
    cmp x8, x2
    b.ge 2f
    stp x8, x9, [x6], #16
    mov x7, x9
    add x0, x0, #16
    b 1b
2:  stp x2, xzr, [x6], #16
    sub x6, x6, x3
    lsr x6, x6, #4
    cmp x0, x5
    b.hs 3f
    ldp x8, x9, [x0]
    cmp x8, x2
    b.ne 3f
    mov x7, x9
    add x0, x0, #16
3:  mov x8, #NEG_INF
    mov x10, x4
    stp x8, xzr, [x10], #16
    stp x2, x7, [x10], #16
4:  cmp x0, x5
    b.hs 5f
    ldp x8, x9, [x0], #16
    stp x8, x9, [x10], #16
    b 4b
5:  sub x1, x10, x4
    lsr x1, x1, #4
    mov x0, x6
    ret

// x0 = func, x1 = n, x2 = X: acc = acc + X, in place
_shift:
    subs x1, x1, #1
    b.eq 2f
1:  ldr x3, [x0, #16]!
    add x3, x3, x2
    str x3, [x0]
    subs x1, x1, #1
    b.ne 1b
2:  ret

// x0 = src, x1 = n, x2 = X, x3 = dst: acc = X - acc, so dst(v) = src(X - v)
// Segment [p_i, p_(i+1)) maps to [X - p_(i+1) + 1, X - p_i], in reverse order.
_reflect:
    add x4, x0, x1, lsl #4
    ldur x5, [x4, #-8]
    mov x6, #NEG_INF
    stp x6, x5, [x3], #16
    add x2, x2, #1
1:  sub x4, x4, #16
    cmp x4, x0
    b.ls 2f
    ldr x5, [x4]
    ldur x6, [x4, #-8]
    sub x5, x2, x5
    stp x5, x6, [x3], #16
    b 1b
2:  ret

// x0 = A, x1 = nA, x2 = B, x3 = nB, x4 = dst -> x0 = n
// dst = A + B, dropping breakpoints where the count doesn't change.
_merge:
    add x1, x0, x1, lsl #4
    add x3, x2, x3, lsl #4
    mov x5, x4
    mov x6, #0                   // count of A
    mov x7, #0                   // count of B
    mov x8, #-1                  // last count written
    mov x15, #POS_INF
1:  mov x9, x15
    cmp x0, x1
    b.hs 2f
    ldr x9, [x0]
2:  mov x10, x15
    cmp x2, x3
    b.hs 3f
    ldr x10, [x2]
3:  cmp x9, x10
    csel x11, x9, x10, le
    cmp x11, x15
    b.eq 6f
    cmp x9, x11
    b.ne 4f
    ldr x6, [x0, #8]
    add x0, x0, #16
4:  cmp x10, x11
    b.ne 5f
    ldr x7, [x2, #8]
    add x2, x2, #16
5:  add x12, x6, x7
    cmp x12, x8
    b.eq 1b
    stp x11, x12, [x5], #16
    mov x8, x12
    b 1b
6:  sub x0, x5, x4
    lsr x0, x0, #4
    ret

// x0 = func, x1 = n, x2 = v -> x0 = count at v
_eval:
    add x1, x0, x1, lsl #4
    ldr x3, [x0, #8]
1:  add x0, x0, #16
    cmp x0, x1
    b.hs 2f
    ldp x4, x5, [x0]
    cmp x4, x2
    b.gt 2f
    mov x3, x5
    b 1b
2:  mov x0, x3
    ret

_main:
    stp x29, x30, [sp, #-96]!
    mov x29, sp
    stp x19, x20, [sp, #16]
    stp x21, x22, [sp, #32]
    stp x23, x24, [sp, #48]
    stp x25, x26, [sp, #64]
    stp x27, x28, [sp, #80]
    sub sp, sp, #16              // printf varargs slot

    adrp x0, input_path@PAGE
    add x0, x0, input_path@PAGEOFF
    mov w1, #O_RDONLY
    bl _open
    cmp w0, #0
    b.lt Lfail
    mov w19, w0
    adrp x1, input@PAGE
    add x1, x1, input@PAGEOFF
    mov x2, #INPUT_SIZE
    bl _read
    cmp x0, #0
    b.lt Lfail
    mov x20, x0
    mov w0, w19
    bl _close

    adrp x0, input@PAGE
    add x0, x0, input@PAGEOFF
    mov x1, x20
    adrp x2, program@PAGE
    add x2, x2, program@PAGEOFF
    bl _parse
    mov x20, x0                  // x20 = end of program

    // Part 1: run the program on ITEM
    adrp x19, program@PAGE
    add x19, x19, program@PAGEOFF
    mov x9, x19
    mov x0, #ITEM
Lp1_next:
    cmp x9, x20
    b.hs Lp1_done
    ldp x10, x11, [x9]
    ldr x12, [x9, #16]
    add x9, x9, #INSTR_SIZE
    tbz x12, #COND_BIT, Lp1_apply
    cmp x0, x11
    tbnz x12, #UPPER_BIT, Lp1_upper
    b.ge Lp1_next
    b Lp1_apply
Lp1_upper:
    b.lt Lp1_next
Lp1_apply:
    tbnz x12, #REFLECT_BIT, Lp1_reflect
    add x0, x0, x10
    b Lp1_next
Lp1_reflect:
    sub x0, x10, x0
    b Lp1_next
Lp1_done:
    str x0, [sp]
    adrp x0, part1_fmt@PAGE
    add x0, x0, part1_fmt@PAGEOFF
    bl _printf

    // Part 2: x21/x22 = count function F and its length, x23 = scratch,
    // x24 = affected side, x25 = unaffected side, x26 = X, x27 = flags
    adrp x21, func_f@PAGE
    add x21, x21, func_f@PAGEOFF
    adrp x23, func_t@PAGE
    add x23, x23, func_t@PAGEOFF
    adrp x24, func_l@PAGE
    add x24, x24, func_l@PAGEOFF
    adrp x25, func_r@PAGE
    add x25, x25, func_r@PAGEOFF
    mov x0, #NEG_INF
    mov x1, #1                   // every input reaches itself once
    stp x0, x1, [x21]
    mov x22, #1
Lp2_next:
    cmp x19, x20
    b.hs Lp2_done
    ldp x26, x2, [x19]
    ldr x27, [x19, #16]
    add x19, x19, #INSTR_SIZE
    tbnz x27, #COND_BIT, Lp2_cond
    mov x0, x21
    mov x1, x22
    mov x2, x26
    tbnz x27, #REFLECT_BIT, Lp2_reflect_all
    bl _shift
    b Lp2_next
Lp2_reflect_all:
    mov x3, x23
    bl _reflect
    mov x0, x21
    mov x21, x23
    mov x23, x0
    b Lp2_next
Lp2_cond:
    mov x0, x21
    mov x1, x22
    tst x27, #F_UPPER            // route the affected side into x24
    csel x3, x25, x24, ne
    csel x4, x24, x25, ne
    bl _split
    tst x27, #F_UPPER
    csel x22, x1, x0, ne         // affected length
    csel x28, x0, x1, ne         // unaffected length
    mov x0, x24
    mov x1, x22
    mov x2, x26
    tbnz x27, #REFLECT_BIT, Lp2_reflect_part
    bl _shift
    mov x2, x24
    b Lp2_merge
Lp2_reflect_part:
    mov x3, x23
    bl _reflect
    mov x2, x23
Lp2_merge:
    mov x0, x25
    mov x1, x28
    mov x3, x22
    mov x4, x21
    bl _merge
    mov x22, x0
    b Lp2_next
Lp2_done:
    mov x0, x21
    mov x1, x22
    mov x2, #ITEM
    bl _eval
    str x0, [sp]
    adrp x0, part2_fmt@PAGE
    add x0, x0, part2_fmt@PAGEOFF
    bl _printf
    mov w0, #0
    b Lexit
Lfail:
    mov w0, #1
Lexit:
    add sp, sp, #16
    ldp x27, x28, [sp, #80]
    ldp x25, x26, [sp, #64]
    ldp x23, x24, [sp, #48]
    ldp x21, x22, [sp, #32]
    ldp x19, x20, [sp, #16]
    ldp x29, x30, [sp], #96
    ret
