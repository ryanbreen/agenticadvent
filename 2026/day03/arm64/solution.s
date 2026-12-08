// Day 3: Foggy Forest - ARM64 Assembly for macOS
//
// Every square has exactly one side whose direction vector d = (dx, dy) has
// dx > 0 and dy >= 0 when its corners are walked in one fixed rotational
// order. So for each ordered pair of trees (a, b) with b - a in that quadrant,
// the other two corners are b + r and a + r with r = (-dy, dx), and each
// square is found exactly once. Part 1 squares are the ones with dy == 0.
//
// Trees are collected in reading order (row-major), so for a fixed a the
// row difference dy only grows as b advances; once dy > a.x the corner a + r
// falls off the left edge for every later b and the inner loop can stop.
// Corner lookups read the raw input buffer: tree at (x, y) <=> buf[y*stride+x].

.global _main
.align 4

.equ O_RDONLY, 0
.equ BUFFER_SIZE, 65536
.equ MAX_TREES, BUFFER_SIZE         // one tree per input byte at most

.section __DATA,__data
input_path: .asciz "../input.txt"
part1_fmt:  .asciz "Part 1: %lld\n"
part2_fmt:  .asciz "Part 2: %lld\n"

.section __DATA,__bss
.align 3
buffer: .space BUFFER_SIZE
trees:  .space MAX_TREES * 8        // (x, y) as two 32-bit ints

.section __TEXT,__text

// x19 = input buffer     x20 = width         x21 = row stride (width + 1)
// x22 = height           x23 = trees base    x24 = trees end
// x25 = part 1 count     x26 = part 2 count
_main:
    sub sp, sp, #96
    stp x29, x30, [sp, #80]
    add x29, sp, #80
    stp x19, x20, [sp, #64]
    stp x21, x22, [sp, #48]
    stp x23, x24, [sp, #32]
    stp x25, x26, [sp, #16]

    // ---- Read the input ----
    adrp x0, input_path@PAGE
    add x0, x0, input_path@PAGEOFF
    mov w1, #O_RDONLY
    bl _open
    tbnz w0, #31, fail
    mov w20, w0                     // fd (x20 is free until parsing)

    adrp x19, buffer@PAGE
    add x19, x19, buffer@PAGEOFF
    mov x1, x19
    mov x2, #BUFFER_SIZE
    bl _read
    mov x21, x0                     // bytes read
    mov w0, w20
    bl _close
    cmp x21, #0
    b.le fail

    // ---- Collect tree coordinates, measure the grid ----
    adrp x23, trees@PAGE
    add x23, x23, trees@PAGEOFF
    mov x8, x19                     // cursor
    add x9, x19, x21                // end of input
    mov x10, x23                    // tree write pointer
    mov x2, #0                      // column
    mov x3, #0                      // row
    mov x20, #0                     // width, set at the first newline
parse:
    cmp x8, x9
    b.hs parse_done
    ldrb w4, [x8], #1
    cmp w4, #'\n'
    b.eq end_of_row
    cmp w4, #'#'
    b.ne 1f
    stp w2, w3, [x10], #8
1:  add x2, x2, #1
    b parse
end_of_row:
    cbnz x20, 2f
    mov x20, x2
2:  mov x2, #0
    add x3, x3, #1
    b parse
parse_done:
    cbnz x20, 3f                    // single line with no newline
    mov x20, x2
3:  cbz x2, 4f                      // last row lacks a trailing newline
    add x3, x3, #1
4:  add x21, x20, #1
    mov x22, x3
    mov x24, x10

    // ---- Count squares ----
    mov x25, #0
    mov x26, #0
    mov x11, x23                    // a
outer:
    cmp x11, x24
    b.hs report
    ldpsw x0, x1, [x11], #8         // (ax, ay); x11 now points at a + 1
    mov x12, x11                    // b
inner:
    cmp x12, x24
    b.hs outer
    ldpsw x2, x3, [x12], #8         // (bx, by)
    sub x5, x3, x1                  // dy >= 0
    subs x7, x0, x5                 // corner a + r: x = ax - dy
    b.lt outer                      // dy only grows from here on
    subs x4, x2, x0                 // dx
    b.le inner
    add x6, x3, x4                  // corner b + r: y = by + dx
    cmp x6, x22
    b.hs inner
    sub x13, x2, x5                 // corner b + r: x = bx - dy
    madd x13, x6, x21, x13
    ldrb w13, [x19, x13]
    cmp w13, #'#'
    b.ne inner
    add x14, x1, x4                 // corner a + r: y = ay + dx
    madd x14, x14, x21, x7
    ldrb w14, [x19, x14]
    cmp w14, #'#'
    b.ne inner
    add x26, x26, #1
    cmp x5, #0
    cinc x25, x25, eq               // axis-aligned when dy == 0
    b inner

report:
    str x25, [sp]                   // variadic args go on the stack
    adrp x0, part1_fmt@PAGE
    add x0, x0, part1_fmt@PAGEOFF
    bl _printf
    str x26, [sp]
    adrp x0, part2_fmt@PAGE
    add x0, x0, part2_fmt@PAGEOFF
    bl _printf
    mov w0, #0
    b exit

fail:
    mov w0, #1
exit:
    ldp x25, x26, [sp, #16]
    ldp x23, x24, [sp, #32]
    ldp x21, x22, [sp, #48]
    ldp x19, x20, [sp, #64]
    ldp x29, x30, [sp, #80]
    add sp, sp, #96
    ret
