// Day 5: Rhythmic Factory - ARM64 Assembly for macOS
// Breadth-first search over microwave display values.
// Part 1: distinct values within three presses. Part 2: every value reachable
// while the display stays at four digits or fewer.

.global _main
.align 4

.equ O_RDONLY, 0
.equ BUF_SIZE, 4096
.equ BTN_SIZE, 16                       // {kind, a, b, pow} as four words
.equ MAX_BUTTONS, BUF_SIZE / 3          // shortest button text is "[N]"
.equ MAX_STATES, 65536
.equ PRESSES, 3
.equ LIMIT, 9999

.equ K_APPEND, 0
.equ K_MUL, 1
.equ K_DIV, 2
.equ K_REPLACE, 3
.equ K_OCT, 4
.equ K_BKSP, 5

.section __TEXT,__cstring
input_path: .asciz "../input.txt"
part1_fmt:  .asciz "Part 1: %llu\n"
part2_fmt:  .asciz "Part 2: %llu\n"

.section __DATA,__bss
.align 4
buffer:  .space BUF_SIZE + 1
.align 4
buttons: .space MAX_BUTTONS * BTN_SIZE
.align 4
states:  .space MAX_STATES * 8
.align 4
queue:   .space (LIMIT + 1) * 2
seen:    .space LIMIT + 1

.section __TEXT,__text

_main:
    sub     sp, sp, #64
    stp     x29, x30, [sp, #48]
    add     x29, sp, #48
    stp     x19, x20, [sp, #32]
    stp     x21, x22, [sp, #16]         // [sp] is the printf vararg slot

    adrp    x0, input_path@PAGE
    add     x0, x0, input_path@PAGEOFF
    mov     w1, #O_RDONLY
    bl      _open
    tbnz    w0, #31, Lmain_fail
    mov     w19, w0

    adrp    x20, buffer@PAGE
    add     x20, x20, buffer@PAGEOFF
    mov     w0, w19
    mov     x1, x20
    mov     x2, #BUF_SIZE
    bl      _read
    tbnz    x0, #63, Lmain_fail
    mov     x21, x0
    mov     w0, w19
    bl      _close

    mov     x0, x20
    add     x1, x20, x21
    adrp    x19, buttons@PAGE
    add     x19, x19, buttons@PAGEOFF
    mov     x2, x19
    bl      parse_buttons
    mov     x20, x0                     // x19..x20 = button records

    mov     x0, x19
    mov     x1, x20
    bl      part1
    str     x0, [sp]
    adrp    x0, part1_fmt@PAGE
    add     x0, x0, part1_fmt@PAGEOFF
    bl      _printf

    mov     x0, x19
    mov     x1, x20
    bl      part2
    str     x0, [sp]
    adrp    x0, part2_fmt@PAGE
    add     x0, x0, part2_fmt@PAGEOFF
    bl      _printf

    mov     w0, #0
    b       Lmain_ret
Lmain_fail:
    mov     w0, #1
Lmain_ret:
    ldp     x21, x22, [sp, #16]
    ldp     x19, x20, [sp, #32]
    ldp     x29, x30, [sp, #48]
    add     sp, sp, #64
    ret

// parse_uint: x0 = text -> x0 = value, x1 = first non-digit. Clobbers x2-x3.
parse_uint:
    mov     x1, x0
    mov     x0, #0
    mov     x3, #10
Lpu_loop:
    ldrb    w2, [x1]
    sub     w2, w2, #'0'
    cmp     w2, #9
    b.hi    Lpu_done
    madd    x0, x0, x3, x2
    add     x1, x1, #1
    b       Lpu_loop
Lpu_done:
    ret

// parse_buttons: x0 = text, x1 = text end, x2 = output -> x0 = output end
parse_buttons:
    stp     x29, x30, [sp, #-48]!
    mov     x29, sp
    stp     x19, x20, [sp, #16]
    stp     x21, x22, [sp, #32]
    mov     x19, x0                     // cursor
    mov     x20, x1                     // end
    mov     x21, x2                     // next record

Lpb_scan:
    cmp     x19, x20
    b.hs    Lpb_done
    ldrb    w9, [x19], #1
    cmp     w9, #'['
    b.ne    Lpb_scan

    ldrb    w9, [x19]
    mov     w22, #K_MUL
    cmp     w9, #'*'
    b.eq    Lpb_operand
    mov     w22, #K_DIV
    cmp     w9, #'/'
    b.eq    Lpb_operand
    mov     w22, #K_OCT
    cmp     w9, #'o'
    b.eq    Lpb_bare
    mov     w22, #K_BKSP
    cmp     w9, #'b'
    b.eq    Lpb_bare

    mov     x0, x19                     // [A] or [A->B]
    bl      parse_uint
    mov     x22, x0
    ldrb    w9, [x1]
    cmp     w9, #'-'
    b.eq    Lpb_replace

    mov     x19, x1
    mov     x9, #10                     // pow = smallest power of ten above A
    mov     x10, #10
Lpb_pow:
    cmp     x9, x22
    b.hi    Lpb_append
    mul     x9, x9, x10
    b       Lpb_pow
Lpb_append:
    mov     w10, #K_APPEND
    stp     w10, w22, [x21]
    stp     wzr, w9, [x21, #8]
    b       Lpb_next

Lpb_replace:
    add     x0, x1, #2                  // skip "->"
    bl      parse_uint
    mov     x19, x1
    mov     w10, #K_REPLACE
    stp     w10, w22, [x21]
    stp     w0, wzr, [x21, #8]
    b       Lpb_next

Lpb_operand:
    add     x0, x19, #1
    bl      parse_uint
    mov     x19, x1
    stp     w22, w0, [x21]
    str     xzr, [x21, #8]
    b       Lpb_next

Lpb_bare:
    stp     w22, wzr, [x21]
    str     xzr, [x21, #8]

Lpb_next:
    add     x21, x21, #BTN_SIZE
    b       Lpb_scan

Lpb_done:
    mov     x0, x21
    ldp     x21, x22, [sp, #32]
    ldp     x19, x20, [sp, #16]
    ldp     x29, x30, [sp], #48
    ret

// apply: x0 = value, x1 = button -> x0 = value after the press.
// Leaf; clobbers x2-x7 and x9-x10 only.
apply:
    ldp     w2, w3, [x1]                // kind, a
    adr     x9, Lap_table
    add     x9, x9, x2, lsl #2
    br      x9
Lap_table:
    b       Lap_append
    b       Lap_mul
    b       Lap_div
    b       Lap_replace
    b       Lap_oct
    b       Lap_bksp

Lap_append:                             // 0 * pow + a covers the empty display
    ldr     w4, [x1, #12]
    madd    x0, x0, x4, x3
    ret

Lap_mul:
    mul     x0, x0, x3
    ret

Lap_div:
    udiv    x0, x0, x3
    ret

Lap_replace:                            // rebuild digit by digit, a -> b
    ldr     w4, [x1, #8]
    mov     x5, #0
    mov     x6, #1
    mov     x7, #10
Lap_rep_loop:
    udiv    x9, x0, x7
    msub    x10, x9, x7, x0
    cmp     x10, x3
    csel    x10, x4, x10, eq
    madd    x5, x10, x6, x5
    mul     x6, x6, x7
    mov     x0, x9
    cbnz    x0, Lap_rep_loop
    mov     x0, x5
    ret

Lap_oct:                                // octal digits read back as decimal
    mov     x5, #0
    mov     x6, #1
    mov     x7, #10
Lap_oct_loop:
    and     x10, x0, #7
    madd    x5, x10, x6, x5
    mul     x6, x6, x7
    lsr     x0, x0, #3
    cbnz    x0, Lap_oct_loop
    mov     x0, x5
    ret

Lap_bksp:
    mov     x7, #10
    udiv    x0, x0, x7
    ret

// part1: x0 = buttons, x1 = buttons end -> x0 = sum of values within PRESSES.
// states[] holds every distinct value in BFS order, so each level is a slice.
part1:
    stp     x29, x30, [sp, #-96]!
    mov     x29, sp
    stp     x19, x20, [sp, #16]
    stp     x21, x22, [sp, #32]
    stp     x23, x24, [sp, #48]
    stp     x25, x26, [sp, #64]
    stp     x27, x28, [sp, #80]
    mov     x19, x0
    mov     x20, x1
    adrp    x21, states@PAGE
    add     x21, x21, states@PAGEOFF
    str     xzr, [x21]
    mov     x22, #1                     // distinct values found
    mov     x23, #0                     // level start
    mov     x24, #PRESSES

Lp1_level:
    mov     x25, x22                    // level end
    mov     x26, x23
Lp1_state:
    cmp     x26, x25
    b.hs    Lp1_level_done
    ldr     x28, [x21, x26, lsl #3]
    add     x26, x26, #1
    mov     x27, x19
Lp1_button:
    cmp     x27, x20
    b.hs    Lp1_state
    mov     x0, x28
    mov     x1, x27
    bl      apply
    add     x27, x27, #BTN_SIZE
    mov     x9, x22                     // newest values first
Lp1_find:
    cbz     x9, Lp1_insert
    sub     x9, x9, #1
    ldr     x10, [x21, x9, lsl #3]
    cmp     x10, x0
    b.eq    Lp1_button
    b       Lp1_find
Lp1_insert:
    str     x0, [x21, x22, lsl #3]
    add     x22, x22, #1
    b       Lp1_button
Lp1_level_done:
    mov     x23, x25
    subs    x24, x24, #1
    b.ne    Lp1_level

    mov     x0, #0
Lp1_sum:
    subs    x22, x22, #1
    ldr     x10, [x21, x22, lsl #3]
    add     x0, x0, x10
    b.ne    Lp1_sum

    ldp     x27, x28, [sp, #80]
    ldp     x25, x26, [sp, #64]
    ldp     x23, x24, [sp, #48]
    ldp     x21, x22, [sp, #32]
    ldp     x19, x20, [sp, #16]
    ldp     x29, x30, [sp], #96
    ret

// part2: x0 = buttons, x1 = buttons end -> x0 = sum of all values reachable
// with the display capped at LIMIT; a press that would exceed it does nothing.
part2:
    stp     x29, x30, [sp, #-96]!
    mov     x29, sp
    stp     x19, x20, [sp, #16]
    stp     x21, x22, [sp, #32]
    stp     x23, x24, [sp, #48]
    stp     x25, x26, [sp, #64]
    stp     x27, x28, [sp, #80]
    mov     x19, x0
    mov     x20, x1
    adrp    x21, queue@PAGE
    add     x21, x21, queue@PAGEOFF
    adrp    x22, seen@PAGE
    add     x22, x22, seen@PAGEOFF
    mov     w9, #1
    strb    w9, [x22]                   // 0 is on the display at the start
    strh    wzr, [x21]
    mov     x23, #0                     // head
    mov     x24, #1                     // tail
    mov     x25, #0                     // sum
    mov     x28, #LIMIT

Lp2_pop:
    cmp     x23, x24
    b.hs    Lp2_done
    ldrh    w26, [x21, x23, lsl #1]
    add     x23, x23, #1
    mov     x27, x19
Lp2_button:
    cmp     x27, x20
    b.hs    Lp2_pop
    mov     x0, x26
    mov     x1, x27
    bl      apply
    add     x27, x27, #BTN_SIZE
    cmp     x0, x28
    b.hi    Lp2_button
    ldrb    w9, [x22, x0]
    cbnz    w9, Lp2_button
    mov     w9, #1
    strb    w9, [x22, x0]
    strh    w0, [x21, x24, lsl #1]
    add     x24, x24, #1
    add     x25, x25, x0
    b       Lp2_button

Lp2_done:
    mov     x0, x25
    ldp     x27, x28, [sp, #80]
    ldp     x25, x26, [sp, #64]
    ldp     x23, x24, [sp, #48]
    ldp     x21, x22, [sp, #32]
    ldp     x19, x20, [sp, #16]
    ldp     x29, x30, [sp], #96
    ret
