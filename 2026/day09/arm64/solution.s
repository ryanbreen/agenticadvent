// Day 9: Peaceful Parlor - ARM64 Assembly for macOS
//
// The board is a grid graph whose open cells must each use exactly two of
// their four edges. Every edge is ON, OFF or undecided; a cell's state byte
// holds its ON edges in the low nibble and its OFF edges in the high nibble
// (bit d = direction d: 0 up, 1 right, 2 down, 3 left).
//
// Part 1 propagates the degree rule to a fixpoint: a cell with two ON edges
// turns its other edges OFF, and a cell with exactly two edges left turns
// them ON. Part 2 continues with a depth-first search on the most
// constrained cell, undoing through a trail. ON edges join path fragments,
// tracked by `other` (each fragment end points at its opposite end), so a
// loop may only close once it covers every open cell.
//
// The grid is padded with a border of '#', so neighbours never need bounds
// checks. Answers are sums of cost(shape) * (1 + row + 1000 * column).
//
// Build: make        Run: make run   (reads ../input.txt)

.global _main
.align 4

.equ O_RDONLY, 0
.equ BUFFER_SIZE, 1 << 17
.equ MAX_CELLS, 1 << 16          // padded grid, up to 256 x 256
.equ ON, 0                        // nibble shift of an edge decision
.equ OFF, 4
.equ BLOCKED, 0xF0                // state of an obstruction: all edges OFF

// Global registers, live from setup to the end of part 2:
//   x19 state bytes        x20 other[] (u32)      x21 popcount table
//   x22 edge trail top     x23 join trail top     x24 queue top
//   x25 queue base         w26 ON edge count      w27 open cell count
//   x28 neighbour offsets (4 x i64: -P, +1, +P, -1)

.section __TEXT,__cstring
input_path: .asciz "../input.txt"
part1_fmt:  .asciz "Part 1: %lld\n"
part2_fmt:  .asciz "Part 2: %lld\n"
bad_input:  .asciz "input is inconsistent or unsolvable"
shape_chars: .asciz "|-F7LJ"

.section __TEXT,__const
shape_masks:  .byte 5, 10, 6, 12, 3, 9
popcount:     .byte 0, 1, 1, 2, 1, 2, 2, 3, 1, 2, 2, 3, 2, 3, 3, 4
cost_by_mask: .byte 0, 0, 0, 11, 0, 2, 5, 0, 0, 13, 3, 0, 7, 0, 0, 0

.section __DATA,__bss
.align 3
dims:       .space 32             // H, W, P (padded width), N (padded cells)
offsets:    .space 32
buffer:     .space BUFFER_SIZE
grid:       .space MAX_CELLS
state:      .space MAX_CELLS
.align 3
other:      .space MAX_CELLS * 4
edge_trail: .space MAX_CELLS * 2 * 4        // one entry per edge: cell << 2 | dir
join_trail: .space MAX_CELLS * 2 * 16       // a, old other[a], b, old other[b]
queue:      .space MAX_CELLS * 5 * 4

.section __TEXT,__text

// set_edge: decide the edge of cell w0 in direction w1 as w2 (ON or OFF).
// Returns w0 = 0 if consistent, 1 on contradiction. Leaf; clobbers x0-x8.
set_edge:
    ldrb w3, [x19, x0]
    orr w4, w3, w3, lsr #4
    lsr w4, w4, w1
    tbnz w4, #0, set_edge_known
    add w4, w1, w2
    mov w5, #1
    lsl w4, w5, w4
    orr w3, w3, w4
    strb w3, [x19, x0]
    ldr x4, [x28, x1, lsl #3]
    add x4, x0, x4                  // x4 = neighbour j
    eor w3, w1, #2                  // the same edge, seen from j
    add w3, w3, w2
    lsl w5, w5, w3
    ldrb w3, [x19, x4]
    orr w3, w3, w5
    strb w3, [x19, x4]
    orr w3, w1, w0, lsl #2
    str w3, [x22], #4
    stp w0, w4, [x24], #8           // both ends need rechecking
    cbnz w2, set_edge_ok
    add w26, w26, #1
    ldr w5, [x20, x0, lsl #2]       // a = far end of i's fragment
    ldr w6, [x20, x4, lsl #2]       // b = far end of j's fragment
    cmp w5, w4
    b.eq set_edge_closed
    ldr w7, [x20, x5, lsl #2]
    ldr w8, [x20, x6, lsl #2]
    stp w5, w7, [x23], #8
    stp w6, w8, [x23], #8
    str w6, [x20, x5, lsl #2]
    str w5, [x20, x6, lsl #2]
set_edge_ok:
    mov w0, #0
    ret
set_edge_closed:                    // a loop may only close over every cell
    cmp w26, w27
    cset w0, ne
    ret
set_edge_known:                     // contradiction iff decided the other way
    lsr w4, w3, w1
    and w4, w4, #1
    cmp w2, #ON
    cset w5, eq
    eor w0, w4, w5
    ret

// undo_to: roll the trails back to x0 (edge) and x1 (join); empty the queue.
// Leaf; clobbers x0-x8.
undo_to:
1:  cmp x22, x0
    b.ls 2f
    ldr w2, [x22, #-4]!
    lsr w3, w2, #2                  // cell
    and w4, w2, #3                  // direction
    mov w5, #0x11
    lsl w6, w5, w4
    ldrb w7, [x19, x3]
    bic w7, w7, w6
    strb w7, [x19, x3]
    ldr x8, [x28, x4, lsl #3]
    add x3, x3, x8
    eor w4, w4, #2
    lsl w6, w5, w4
    ldrb w7, [x19, x3]
    bic w7, w7, w6
    strb w7, [x19, x3]
    b 1b
2:  cmp x23, x1
    b.ls 3f
    ldp w2, w3, [x23, #-16]         // a, old other[a]
    ldp w4, w5, [x23, #-8]          // b, old other[b]
    sub x23, x23, #16
    str w5, [x20, x4, lsl #2]
    str w3, [x20, x2, lsl #2]
    b 2b
3:  mov x24, x25
    ret

// propagate: apply the degree rule to queued cells until the queue drains.
// Returns w0 = 0 if consistent, 1 on contradiction. Clobbers x0-x14.
propagate:
    stp x29, x30, [sp, #-16]!
    mov x29, sp
propagate_next:
    cmp x24, x25
    b.eq propagate_done
    ldr w12, [x24, #-4]!
    ldrb w3, [x19, x12]
    and w4, w3, #15                 // ON edges
    orr w5, w3, w3, lsr #4
    mvn w5, w5
    and w13, w5, #15                // undecided edges
    ldrb w6, [x21, x4]
    ldrb w7, [x21, x13]
    cmp w6, #2
    b.hi propagate_fail
    add w8, w6, w7
    cmp w8, #2
    b.lo propagate_fail
    cbz w13, propagate_next
    mov w14, #OFF
    cmp w6, #2
    b.eq propagate_force
    cmp w8, #2
    b.ne propagate_next
    mov w14, #ON
propagate_force:                    // set every undecided edge to w14
    rbit w1, w13
    clz w1, w1
    sub w2, w13, #1
    and w13, w13, w2
    mov w0, w12
    mov w2, w14
    bl set_edge
    cbnz w0, propagate_fail
    cbnz w13, propagate_force
    b propagate_next
propagate_done:
    mov w0, #0
    ldp x29, x30, [sp], #16
    ret
propagate_fail:
    mov w0, #1
    ldp x29, x30, [sp], #16
    ret

// pick: the open cell with the fewest undecided edges (ties: most ON edges).
// Returns w0 = cell and w1 = one of its undecided directions, or w0 = -1.
// Leaf; clobbers x0-x8.
pick:
    adrp x2, dims@PAGE
    add x2, x2, dims@PAGEOFF
    ldr x2, [x2, #24]
    mov w0, #-1
    mov w6, #0xFF                   // best key = 4 * undecided - ON
    mov x3, #0
1:  ldrb w4, [x19, x3]
    orr w5, w4, w4, lsr #4
    mvn w5, w5
    and w5, w5, #15
    cbz w5, 2f
    and w4, w4, #15
    ldrb w4, [x21, x4]
    ldrb w7, [x21, x5]
    lsl w7, w7, #2
    sub w7, w7, w4
    cmp w7, w6
    b.hs 2f
    mov w6, w7
    mov w0, w3
    mov w8, w5
    cmp w6, #7                      // two undecided, one ON: can't do better
    b.eq 3f
2:  add x3, x3, #1
    cmp x3, x2
    b.lo 1b
    tbnz w0, #31, 4f
3:  rbit w1, w8
    clz w1, w1
4:  ret

// solve: depth-first search for the single loop. On success (w0 = 0) the
// state holds the solution; otherwise (w0 = 1) it is restored.
solve:
    stp x29, x30, [sp, #-48]!
    mov x29, sp
    bl pick
    tbnz w0, #31, solve_complete
    stp x22, x23, [sp, #16]         // trail marks
    str w26, [sp, #32]
    stp w0, w1, [sp, #40]           // the edge to branch on
    mov w2, #ON
solve_try:
    str w2, [sp, #36]
    ldp w0, w1, [sp, #40]
    bl set_edge
    cbnz w0, solve_undo
    bl propagate
    cbnz w0, solve_undo
    bl solve
    cbz w0, solve_return
solve_undo:
    ldp x0, x1, [sp, #16]
    bl undo_to
    ldr w26, [sp, #32]
    ldr w2, [sp, #36]
    cmp w2, #OFF
    b.eq solve_fail
    mov w2, #OFF
    b solve_try
solve_complete:
    cmp w26, w27
    cset w0, ne
    b solve_return
solve_fail:
    mov w0, #1
solve_return:
    ldp x29, x30, [sp], #48
    ret

// total: x0 = print time of every trace whose shape is decided. Leaf.
total:
    adrp x1, dims@PAGE
    add x1, x1, dims@PAGEOFF
    ldp x2, x3, [x1]                // H, W
    ldr x4, [x1, #16]               // P
    adrp x5, cost_by_mask@PAGE
    add x5, x5, cost_by_mask@PAGEOFF
    mov x0, #0
    mov x6, #0                      // row
    mov x10, #1000
1:  madd x7, x6, x4, x4
    add x7, x7, #1                  // padded index of (row, 0)
    add x8, x6, #1                  // position factor
    mov x9, x3
2:  ldrb w11, [x19, x7]
    and w11, w11, #15
    ldrb w11, [x5, x11]
    madd x0, x11, x8, x0
    add x8, x8, x10
    add x7, x7, #1
    subs x9, x9, #1
    b.ne 2b
    add x6, x6, #1
    cmp x6, x2
    b.lo 1b
    ret

_main:
    sub sp, sp, #112
    stp x29, x30, [sp, #96]
    add x29, sp, #96
    stp x19, x20, [sp, #80]
    stp x21, x22, [sp, #64]
    stp x23, x24, [sp, #48]
    stp x25, x26, [sp, #32]
    stp x27, x28, [sp, #16]

    adrp x0, input_path@PAGE
    add x0, x0, input_path@PAGEOFF
    mov w1, #O_RDONLY
    bl _open
    tbnz w0, #31, fail
    mov w19, w0
    adrp x20, buffer@PAGE
    add x20, x20, buffer@PAGEOFF
    mov w0, w19
    mov x1, x20
    mov x2, #BUFFER_SIZE
    bl _read
    mov x21, x0
    mov w0, w19
    bl _close
    cmp x21, #0
    b.le fail

    // Dimensions: W = first line's length, H = lines, padded by one all round.
    mov x22, #0
1:  ldrb w0, [x20, x22]
    cmp w0, #'\n'
    b.eq 2f
    add x22, x22, #1
    cmp x22, x21
    b.lo 1b
2:  add x0, x22, #1
    add x1, x21, #1                 // tolerate a missing final newline
    udiv x23, x1, x0                // H
    add x24, x22, #2                // P
    add x0, x23, #2
    mul x25, x0, x24                // N
    mov x0, #MAX_CELLS
    cmp x25, x0
    b.hi fail
    adrp x0, dims@PAGE
    add x0, x0, dims@PAGEOFF
    stp x23, x22, [x0]
    stp x24, x25, [x0, #16]

    // Copy the board into a '#'-padded grid.
    adrp x26, grid@PAGE
    add x26, x26, grid@PAGEOFF
    mov x0, x26
    mov w1, #'#'
    mov x2, x25
    bl _memset
    add x28, x26, x24
    add x28, x28, #1
    mov x19, x20
    mov x27, #0
3:  mov x0, x28
    mov x1, x19
    mov x2, x22
    bl _memcpy
    add x19, x19, x22
    add x19, x19, #1
    add x28, x28, x24
    add x27, x27, #1
    cmp x27, x23
    b.lo 3b

    // Global registers.
    mov x14, x26                    // grid, kept through the seeding below
    mov x13, x25                    // N
    adrp x28, offsets@PAGE
    add x28, x28, offsets@PAGEOFF
    neg x0, x24
    mov x1, #1
    stp x0, x1, [x28]
    mov x1, #-1
    stp x24, x1, [x28, #16]
    adrp x19, state@PAGE
    add x19, x19, state@PAGEOFF
    adrp x20, other@PAGE
    add x20, x20, other@PAGEOFF
    adrp x21, popcount@PAGE
    add x21, x21, popcount@PAGEOFF
    adrp x22, edge_trail@PAGE
    add x22, x22, edge_trail@PAGEOFF
    adrp x23, join_trail@PAGE
    add x23, x23, join_trail@PAGEOFF
    adrp x25, queue@PAGE
    add x25, x25, queue@PAGEOFF
    mov x24, x25
    mov w26, #0
    mov w27, #0

    // Every cell is its own fragment; edges into obstructions are OFF.
    mov x12, #0
4:  str w12, [x20, x12, lsl #2]
    ldrb w0, [x14, x12]
    mov w1, #BLOCKED
    cmp w0, #'#'
    b.eq 6f
    add w27, w27, #1
    mov w1, #0
    mov x2, #0
5:  ldr x3, [x28, x2, lsl #3]
    add x3, x12, x3
    ldrb w3, [x14, x3]
    cmp w3, #'#'
    b.ne 7f
    add w4, w2, #OFF
    mov w5, #1
    lsl w5, w5, w4
    orr w1, w1, w5
7:  add x2, x2, #1
    cmp x2, #4
    b.lo 5b
6:  strb w1, [x19, x12]
    add x12, x12, #1
    cmp x12, x13
    b.lo 4b

    // Undamaged traces fix all four of their edges.
    adrp x9, shape_chars@PAGE
    add x9, x9, shape_chars@PAGEOFF
    adrp x10, shape_masks@PAGE
    add x10, x10, shape_masks@PAGEOFF
    mov x12, #0
8:  ldrb w0, [x14, x12]
    mov x1, #0
9:  ldrb w2, [x9, x1]
    cbz w2, 11f
    cmp w2, w0
    b.eq 10f
    add x1, x1, #1
    b 9b
10: ldrb w15, [x10, x1]
    mov x11, #0
12: mov w0, w12
    mov w1, w11
    lsr w2, w15, w11
    and w2, w2, #1
    eor w2, w2, #1
    lsl w2, w2, #2                  // ON if the shape uses this edge, else OFF
    bl set_edge
    cbnz w0, inconsistent
    add x11, x11, #1
    cmp x11, #4
    b.lo 12b
11: add x12, x12, #1
    cmp x12, x13
    b.lo 8b

    // Part 1: propagate from every open cell.
    mov x12, #0
13: ldrb w0, [x14, x12]
    cmp w0, #'#'
    b.eq 14f
    str w12, [x24], #4
14: add x12, x12, #1
    cmp x12, x13
    b.lo 13b
    bl propagate
    cbnz w0, inconsistent
    bl total
    str x0, [sp]
    adrp x0, part1_fmt@PAGE
    add x0, x0, part1_fmt@PAGEOFF
    bl _printf

    // Part 2: search for the single closed loop.
    bl solve
    cbnz w0, inconsistent
    bl total
    str x0, [sp]
    adrp x0, part2_fmt@PAGE
    add x0, x0, part2_fmt@PAGEOFF
    bl _printf
    mov w0, #0
    b exit

inconsistent:
    adrp x0, bad_input@PAGE
    add x0, x0, bad_input@PAGEOFF
    bl _puts
fail:
    mov w0, #1
exit:
    ldp x27, x28, [sp, #16]
    ldp x25, x26, [sp, #32]
    ldp x23, x24, [sp, #48]
    ldp x21, x22, [sp, #64]
    ldp x19, x20, [sp, #80]
    ldp x29, x30, [sp, #96]
    add sp, sp, #112
    ret
