// Day 6: Obscured Airfield - ARM64 Assembly for macOS
//
// The lights form an N x N grid graph. Two BFS passes recover every light's
// grid coordinates: one from a corner c0 (degree 2) and one from a corner c1
// on the same edge (distance N-1 from c0). With c0 at (0,0), c1 at (L,0) and
// L = N-1:  d0 = x + y  and  d1 = (L - x) + y, so
//     x = (d0 - d1 + L) / 2      y = (d0 + d1 - L) / 2
// Part 1: the centre light is the one with d0 == d1 == L.
// Part 2: find the rotation/reflection that maps the grid offsets of lights
// 2 and 3 (relative to light 1) onto the target offsets, then apply it to
// light 2026's offset and add light 1's target position.
//
// On ARM64 macOS, printf varargs are passed on the stack, not in registers.

.global _main
.align 4

.equ O_RDONLY, 0
.equ BUFFER_SIZE, 65536
.equ MAX_ID, 4096           // light IDs must be below this
.equ MAX_DEGREE, 4          // grid lights have at most four wires

// Target placement for part 2
.equ T1X, 47
.equ T1Y, 30
.equ T2X, 29
.equ T2Y, 59
.equ T3X, 56
.equ T3Y, 35
.equ QUERY_ID, 2026

.section __DATA,__data
.align 3
input_path: .asciz "../input.txt"
part1_fmt:  .asciz "Part 1: %lld\n"
part2_fmt:  .asciz "Part 2: %lld,%lld\n"

.section __DATA,__bss
.align 4
buffer: .space BUFFER_SIZE + 1
.align 4
adj:    .space MAX_ID * MAX_DEGREE * 2     // halfword neighbour IDs, 4 per light
deg:    .space MAX_ID                      // byte degree per light
.align 4
dist0:  .space MAX_ID * 2                  // signed halfword BFS distance from c0
dist1:  .space MAX_ID * 2                  // signed halfword BFS distance from c1
queue:  .space MAX_ID * 2

.section __TEXT,__text

// Append \to to the adjacency list of \from. Clobbers w9, x10.
.macro LINK from, to
    ldrb w9, [x23, \from, uxtw]
    add x10, x22, \from, uxtw #3
    strh \to, [x10, w9, uxtw #1]
    add w9, w9, #1
    strb w9, [x23, \from, uxtw]
.endm

_main:
    stp x29, x30, [sp, #-96]!
    mov x29, sp
    stp x19, x20, [sp, #16]
    stp x21, x22, [sp, #32]
    stp x23, x24, [sp, #48]
    stp x25, x26, [sp, #64]
    stp x27, x28, [sp, #80]
    sub sp, sp, #16             // outgoing printf varargs

    // ---- Read the whole input ----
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
    mov x2, #BUFFER_SIZE
    bl _read
    mov x21, x0
    mov x0, x19
    bl _close
    cmp x21, #0
    b.le fail
    add x21, x20, x21           // x21 = end of input (byte there is 0)

    // ---- Parse "id-n1,n2,..." lines into an undirected adjacency list ----
    adrp x22, adj@PAGE
    add x22, x22, adj@PAGEOFF
    adrp x23, deg@PAGE
    add x23, x23, deg@PAGEOFF

parse_line:
    cmp x20, x21
    b.hs parse_done
    ldrb w0, [x20]
    sub w0, w0, #'0'
    cmp w0, #9
    b.ls 1f
    add x20, x20, #1            // skip blank lines / stray whitespace
    b parse_line
1:  mov x0, x20
    bl parse_uint
    mov w24, w0                 // w24 = light on the left of the dash
    add x20, x1, #1             // skip '-'
parse_neighbour:
    mov x0, x20
    bl parse_uint
    LINK w24, w0
    LINK w0, w24
    ldrb w2, [x1]
    add x20, x1, #1
    cmp w2, #','
    b.eq parse_neighbour
    b parse_line
parse_done:

    // ---- c0 = any corner ----
    mov x24, #0
1:  ldrb w0, [x23, x24]
    cmp w0, #2
    b.eq 2f
    add x24, x24, #1
    cmp x24, #MAX_ID
    b.lo 1b
    b fail
2:  mov x0, x24
    adrp x1, dist0@PAGE
    add x1, x1, dist0@PAGEOFF
    bl bfs
    lsr x25, x0, #1             // x25 = L = N - 1 (opposite corner is 2L away)

    // ---- c1 = a corner at distance L from c0, then BFS from it ----
    adrp x26, dist0@PAGE
    add x26, x26, dist0@PAGEOFF
    adrp x27, dist1@PAGE
    add x27, x27, dist1@PAGEOFF
    mov x24, #0
1:  ldrb w0, [x23, x24]
    cmp w0, #2
    b.ne 2f
    ldrsh x0, [x26, x24, lsl #1]
    cmp x0, x25
    b.eq 3f
2:  add x24, x24, #1
    cmp x24, #MAX_ID
    b.lo 1b
    b fail
3:  mov x0, x24
    mov x1, x27
    bl bfs

    // ---- Part 1: the light with d0 == d1 == L ----
    mov x24, #0
1:  ldrsh x0, [x26, x24, lsl #1]
    ldrsh x1, [x27, x24, lsl #1]
    cmp x0, x25
    ccmp x1, x25, #0, eq
    b.eq 2f
    add x24, x24, #1
    cmp x24, #MAX_ID
    b.lo 1b
    b fail
2:  str x24, [sp]
    adrp x0, part1_fmt@PAGE
    add x0, x0, part1_fmt@PAGEOFF
    bl _printf

    // ---- Part 2: offsets of lights 2, 3 and QUERY_ID from light 1 ----
    mov x0, #1
    mov x1, x25
    bl coords
    mov x19, x0                 // (x19, x20) = light 1
    mov x20, x1

    mov x0, #2
    mov x1, x25
    bl coords
    sub x21, x0, x19            // (x21, x22) = light 2 - light 1
    sub x22, x1, x20

    mov x0, #3
    mov x1, x25
    bl coords
    sub x23, x0, x19            // (x23, x24) = light 3 - light 1
    sub x24, x1, x20

    mov x0, #QUERY_ID
    mov x1, x25
    bl coords
    sub x26, x0, x19            // (x26, x27) = query - light 1
    sub x27, x1, x20

    // Try all eight grid orientations
    mov x28, #0
orient_loop:
    mov x0, x21
    mov x1, x22
    mov x2, x28
    bl orient
    cmp x0, #(T2X - T1X)
    ccmp x1, #(T2Y - T1Y), #0, eq
    b.ne orient_next
    mov x0, x23
    mov x1, x24
    mov x2, x28
    bl orient
    cmp x0, #(T3X - T1X)
    ccmp x1, #(T3Y - T1Y), #0, eq
    b.eq orient_found
orient_next:
    add x28, x28, #1
    cmp x28, #8
    b.lo orient_loop
    b fail

orient_found:
    mov x0, x26
    mov x1, x27
    mov x2, x28
    bl orient
    add x0, x0, #T1X
    add x1, x1, #T1Y
    stp x0, x1, [sp]
    adrp x0, part2_fmt@PAGE
    add x0, x0, part2_fmt@PAGEOFF
    bl _printf

    mov w0, #0
    b exit

fail:
    mov w0, #1
exit:
    add sp, sp, #16
    ldp x27, x28, [sp, #80]
    ldp x25, x26, [sp, #64]
    ldp x23, x24, [sp, #48]
    ldp x21, x22, [sp, #32]
    ldp x19, x20, [sp, #16]
    ldp x29, x30, [sp], #96
    ret

// parse_uint: x0 = pointer to a decimal digit.
// Returns x0 = value, x1 = pointer to the first non-digit.
parse_uint:
    mov x1, x0
    mov x0, #0
    mov x3, #10
1:  ldrb w2, [x1]
    sub w2, w2, #'0'
    cmp w2, #9
    b.hi 2f
    madd x0, x0, x3, x2
    add x1, x1, #1
    b 1b
2:  ret

// bfs: x0 = start light, x1 = signed halfword distance array (MAX_ID entries).
// Fills distances (-1 = unreachable) and returns x0 = the largest distance.
bfs:
    // dist[*] = -1
    movi v0.2d, #0xffffffffffffffff
    mov x9, x1
    add x10, x1, #(MAX_ID * 2)
1:  stp q0, q0, [x9], #32
    cmp x9, x10
    b.lo 1b

    adrp x2, queue@PAGE
    add x2, x2, queue@PAGEOFF
    adrp x11, adj@PAGE
    add x11, x11, adj@PAGEOFF
    adrp x12, deg@PAGE
    add x12, x12, deg@PAGEOFF

    strh wzr, [x1, x0, lsl #1]
    strh w0, [x2]
    mov x3, #0                  // head
    mov x4, #1                  // tail
bfs_pop:
    cmp x3, x4
    b.eq bfs_done
    ldrh w5, [x2, x3, lsl #1]
    add x3, x3, #1
    ldrh w6, [x1, x5, lsl #1]
    add w6, w6, #1              // distance of unvisited neighbours
    ldrb w7, [x12, x5]
    add x8, x11, x5, lsl #3
bfs_edge:
    cbz w7, bfs_pop
    sub w7, w7, #1
    ldrh w9, [x8], #2
    ldrsh w10, [x1, x9, lsl #1]
    tbz w10, #31, bfs_edge      // already visited
    strh w6, [x1, x9, lsl #1]
    strh w9, [x2, x4, lsl #1]
    add x4, x4, #1
    b bfs_edge
bfs_done:
    sub x4, x4, #1              // the last light dequeued is the farthest
    ldrh w5, [x2, x4, lsl #1]
    ldrsh x0, [x1, x5, lsl #1]
    ret

// coords: x0 = light ID, x1 = L. Returns (x0, x1) = grid (x, y) of that light.
coords:
    adrp x2, dist0@PAGE
    add x2, x2, dist0@PAGEOFF
    adrp x3, dist1@PAGE
    add x3, x3, dist1@PAGEOFF
    ldrsh x2, [x2, x0, lsl #1]
    ldrsh x3, [x3, x0, lsl #1]
    sub x0, x2, x3
    add x0, x0, x1
    asr x0, x0, #1              // x = (d0 - d1 + L) / 2
    add x2, x2, x3
    sub x1, x2, x1
    asr x1, x1, #1              // y = (d0 + d1 - L) / 2
    ret

// orient: (x0, x1) = vector, x2 = orientation 0..7.
// Bit 0 swaps the axes, bit 1 negates x, bit 2 negates y.
orient:
    tbz x2, #0, 1f
    mov x3, x0
    mov x0, x1
    mov x1, x3
1:  tbz x2, #1, 2f
    neg x0, x0
2:  tbz x2, #2, 3f
    neg x1, x1
3:  ret
