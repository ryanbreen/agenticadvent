// Day 2: Fulminating Farmland - ARM64 Assembly for macOS
//
// Waypoints repeat r o y g b v, so colours are indices 0..5 on a ring of 6.
// From colour p, an instruction for colour c travels ((c - p) mod 6) or 6 if c == p.
//
// Part 1 walks the program as written. The same pass counts each colour.
// Part 2 is greedy on those counts: at colour p, take every p left (6 each),
// then the farthest remaining colour, trying p-1, p-2, ... (distance 5, 4, ...).
//
// printf varargs go on the stack on Apple arm64.

.global _main
.align 4

.equ O_RDONLY, 0
.equ BUFFER_SIZE, 65536
.equ RING, 6

.section __TEXT,__cstring
input_path: .asciz "../input.txt"
part1_fmt:  .asciz "Part 1: %llu\n"
part2_fmt:  .asciz "Part 2: %llu\n"

.section __TEXT,__const
// Colour index for 'a'..'z'; 0xFF marks a letter that is not a waypoint colour.
color_of:
    .byte 0xFF, 4, 0xFF, 0xFF, 0xFF, 0xFF, 3, 0xFF      // a b c d e f g h
    .byte 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 1, 0xFF   // i j k l m n o p
    .byte 0xFF, 0, 0xFF, 0xFF, 0xFF, 5, 0xFF, 0xFF      // q r s t u v w x
    .byte 2, 0xFF                                       // y z

.section __DATA,__bss
.align 4
buffer: .space BUFFER_SIZE

.section __TEXT,__text

// Stack frame: [sp] printf vararg, [sp+16 .. sp+39] six u32 colour counts.
_main:
    stp x29, x30, [sp, #-48]!
    mov x29, sp
    stp x19, x20, [sp, #16]
    stp x21, x22, [sp, #32]
    sub sp, sp, #48

    // ---- read ../input.txt ----
    adrp x0, input_path@PAGE
    add x0, x0, input_path@PAGEOFF
    mov w1, #O_RDONLY
    bl _open
    tbnz w0, #31, fail
    mov w19, w0                     // fd

    adrp x20, buffer@PAGE
    add x20, x20, buffer@PAGEOFF
    mov w0, w19
    mov x1, x20
    mov x2, #BUFFER_SIZE
    bl _read
    mov x21, x0                     // bytes read
    mov w0, w19
    bl _close
    cmp x21, #0
    b.le fail

    // ---- part 1, counting colours on the way ----
    // x9 table, x10 counts, x11 cursor, x12 end, w13 colour, w14 instructions, x19 total
    adrp x9, color_of@PAGE
    add x9, x9, color_of@PAGEOFF
    add x10, sp, #16
    stp xzr, xzr, [x10]
    str xzr, [x10, #16]
    mov x11, x20
    add x12, x20, x21
    mov w13, #0
    mov w14, #0
    mov x19, #0

p1_next:
    cmp x11, x12
    b.hs p1_done
    ldrb w0, [x11], #1
    sub w0, w0, #'a'
    cmp w0, #25
    b.hi p1_next                    // not a lowercase letter
    ldrb w0, [x9, w0, uxtw]
    tbnz w0, #7, p1_next            // not a colour

    ldr w1, [x10, w0, uxtw #2]
    add w1, w1, #1
    str w1, [x10, w0, uxtw #2]
    add w14, w14, #1

    subs w1, w0, w13                // c - p in -5..5
    add w2, w1, #RING
    csel w1, w2, w1, le             // 0 -> 6, negative -> wrap
    add x19, x19, w1, uxtw
    mov w13, w0
    b p1_next

p1_done:
    // ---- part 2: greedy over the colour counts ----
    // w13 colour, w14 instructions left, x20 total
    mov w13, #0
    mov x20, #0

p2_stay:
    ldr w1, [x10, w13, uxtw #2]     // every instruction for our own colour is a full lap
    str wzr, [x10, w13, uxtw #2]
    sub w14, w14, w1
    add w1, w1, w1, lsl #1
    add x20, x20, w1, uxtw #1       // + 6 * count
    cbz w14, p2_done

    mov w2, #RING - 1               // own colour is used up, so some d in 5..1 has one left
p2_try:
    add w3, w13, w2
    subs w4, w3, #RING
    csel w3, w4, w3, hs             // c = (p + d) mod 6
    ldr w5, [x10, w3, uxtw #2]
    cbnz w5, p2_take
    sub w2, w2, #1
    b p2_try

p2_take:
    sub w5, w5, #1
    str w5, [x10, w3, uxtw #2]
    sub w14, w14, #1
    add x20, x20, x2
    mov w13, w3
    b p2_stay

p2_done:
    str x19, [sp]
    adrp x0, part1_fmt@PAGE
    add x0, x0, part1_fmt@PAGEOFF
    bl _printf

    str x20, [sp]
    adrp x0, part2_fmt@PAGE
    add x0, x0, part2_fmt@PAGEOFF
    bl _printf

    mov w0, #0
    b done

fail:
    mov w0, #1

done:
    add sp, sp, #48
    ldp x21, x22, [sp, #32]
    ldp x19, x20, [sp, #16]
    ldp x29, x30, [sp], #48
    ret
