// Day 10: Icy Expanse - ARM64 Assembly for macOS
//
// Every robot sits alone in its own walled maze together with exactly one
// shelter, so robots never meet. Each maze is flooded breadth-first from its
// shelter; that numbers its open cells (the shelter is cell 0) and gives each
// cell's distance to the shelter.
//
// Part 1 moves robots one at a time, so a region costs the sum of its robots'
// distances. Part 2 broadcasts every move to all robots: a state is the tuple
// of robot cells, packed `bits` bits per maze into one 64-bit key. A* over
// those states uses h = max robot distance, which changes by at most one per
// move and so is consistent. Open states sit in a bucket queue indexed by
// f = g + h, singly linked through a pool; best g per state lives in an open
// addressing hash table whose entries are tagged with the region's epoch, so
// the table never needs clearing.
//
// Build: make        Run: make run   (reads ../input.txt)

.global _main
.align 4

.equ O_RDONLY, 0
.equ BUFFER_SIZE, 1 << 16
.equ MAX_SPAN, 1 << 14            // bytes of one region: rows * (width + 1)
.equ MAX_CELLS, 2048              // open cells of one maze
.equ MAX_GROUPS, 16               // mazes (robots) per region
.equ GROUP_BYTES, MAX_CELLS * 16  // per cell, four moves of (dist << 16 | cell)
.equ UNSEEN_BIT, 15               // lid[] entries start as 0xFFFF
.equ MAX_F, 4096                  // bucket queue size
.equ TABLE_BITS, 19
.equ TABLE_SIZE, 1 << TABLE_BITS  // entry: key u64, g u16, h u16, epoch u32
.equ POOL_SIZE, TABLE_SIZE / 2    // entry: table slot u32, next u32
.equ HASH_MULT, 0x9E3779B97F4A7C15

.section __TEXT,__cstring
input_path: .asciz "../input.txt"
part1_fmt:  .asciz "Part 1: %lld\n"
part2_fmt:  .asciz "Part 2: %lld\n"
bad_input:  .asciz "input is malformed, too large or unsolvable"

.section __DATA,__bss
.align 3
deltas:     .space 32             // neighbour offsets: -P, +P, -1, +1
buffer:     .space BUFFER_SIZE
lid:        .space MAX_SPAN * 2   // region byte offset -> cell number in its maze
cells:      .space MAX_CELLS * 4  // cell number -> region byte offset
dist:       .space MAX_CELLS * 2  // cell number -> distance to the shelter
starts:     .space MAX_GROUPS * 2 // robot cell number per maze
heads:      .space MAX_F * 4
steps:      .space MAX_GROUPS * GROUP_BYTES
pool:       .space POOL_SIZE * 8
table:      .space TABLE_SIZE * 16

.section __TEXT,__text

_main:
    stp x29, x30, [sp, #-64]!
    mov x29, sp
    stp x19, x20, [sp, #16]
    stp x21, x22, [sp, #32]
    sub sp, sp, #16                 // printf's stack argument

    adrp x0, input_path@PAGE
    add x0, x0, input_path@PAGEOFF
    mov w1, #O_RDONLY
    bl _open
    tbnz w0, #31, fail
    mov w19, w0
    adrp x20, buffer@PAGE
    add x20, x20, buffer@PAGEOFF
    mov x1, x20
    mov x2, #BUFFER_SIZE - 1
    bl _read
    mov x21, x0
    mov w0, w19
    bl _close
    cmp x21, #0
    b.le fail
    strb wzr, [x20, x21]

    mov x19, x20                    // x19 = cursor
    mov x20, #1                     // x20 = part 1 product
    mov x21, #1                     // x21 = part 2 product
    mov w22, #0                     // w22 = region epoch
next_region:
    ldrb w9, [x19]
    cbz w9, report
    cmp w9, #'\n'
    b.ne 1f
    add x19, x19, #1
    b next_region
1:  mov x0, x19
    bl load_region
    mov x19, x0
    mul x20, x20, x1
    add w22, w22, #1
    mov x0, x2
    mov w1, w3
    mov w2, w4
    mov w3, w5
    mov w4, w22
    bl search
    mul x21, x21, x0
    b next_region

report:
    str x20, [sp]
    adrp x0, part1_fmt@PAGE
    add x0, x0, part1_fmt@PAGEOFF
    bl _printf
    str x21, [sp]
    adrp x0, part2_fmt@PAGE
    add x0, x0, part2_fmt@PAGEOFF
    bl _printf

    mov w0, #0
    add sp, sp, #16
    ldp x21, x22, [sp, #32]
    ldp x19, x20, [sp, #16]
    ldp x29, x30, [sp], #64
    ret

fail:
    adrp x0, bad_input@PAGE
    add x0, x0, bad_input@PAGEOFF
    bl _puts
    mov w0, #1
    bl _exit

// load_region: x0 = first byte of a region. Numbers every maze's cells and
// fills its step table. Returns x0 = first byte after the region, x1 = sum of
// robot distances, x2 = packed start state, w3 = maze count, w4 = bits per
// maze, w5 = largest robot distance.
load_region:
    stp x29, x30, [sp, #-96]!
    mov x29, sp
    stp x19, x20, [sp, #16]
    stp x21, x22, [sp, #32]
    stp x23, x24, [sp, #48]
    stp x25, x26, [sp, #64]
    stp x27, x28, [sp, #80]

    mov x19, x0                     // x19 = region grid
1:  ldrb w9, [x0], #1
    cmp w9, #'\n'
    b.ne 1b
    sub x20, x0, x19                // x20 = P, row pitch (width + newline)
    mov x0, x19
2:  ldrb w9, [x0]                   // every row of a region starts with '#'
    cmp w9, #'#'
    b.ne 3f
    add x0, x0, x20
    b 2b
3:  sub x21, x0, x19                // x21 = region bytes
    cmp x21, #MAX_SPAN
    b.hi fail

    adrp x7, deltas@PAGE            // x7 = deltas, for the whole function
    add x7, x7, deltas@PAGEOFF
    neg x9, x20
    stp x9, x20, [x7]
    mov x9, #-1
    mov x10, #1
    stp x9, x10, [x7, #16]

    adrp x27, lid@PAGE              // x27 = lid[]
    add x27, x27, lid@PAGEOFF
    mov w9, #0xFFFF
    mov x10, #0
4:  strh w9, [x27, x10, lsl #1]
    add x10, x10, #1
    cmp x10, x21
    b.lo 4b

    adrp x28, cells@PAGE            // x28 = cells[]
    add x28, x28, cells@PAGEOFF
    adrp x13, dist@PAGE             // x13 = dist[]
    add x13, x13, dist@PAGEOFF
    mov x22, #0                     // x22 = scan offset
    mov w23, #0                     // w23 = mazes found
    mov x24, #0                     // x24 = sum of robot distances
    mov w25, #0                     // w25 = most cells in a maze
    mov w26, #0                     // w26 = largest robot distance

scan:
    cmp x22, x21
    b.hs scan_done
    ldrb w9, [x19, x22]
    cmp w9, #'S'
    b.ne scan_next
    cmp w23, #MAX_GROUPS
    b.hs fail

    // Breadth-first flood from the shelter: cells are numbered in visit order.
    strh wzr, [x27, x22, lsl #1]
    str w22, [x28]
    strh wzr, [x13]
    mov w14, #0                     // w14 = queue head
    mov w15, #1                     // w15 = cells numbered
    mov w12, #-1                    // w12 = robot's cell number
flood:
    ldr w9, [x28, w14, uxtw #2]
    ldrb w10, [x19, x9]
    cmp w10, #'@'
    csel w12, w14, w12, eq
    ldrh w11, [x13, w14, uxtw #1]
    add w11, w11, #1
    mov x6, #0
flood_dir:
    ldr x10, [x7, x6, lsl #3]
    add x10, x9, x10
    ldrb w8, [x19, x10]
    cmp w8, #'#'
    b.eq flood_next
    ldrh w8, [x27, x10, lsl #1]
    tbz w8, #UNSEEN_BIT, flood_next
    cmp w15, #MAX_CELLS
    b.hs fail
    strh w15, [x27, x10, lsl #1]
    str w10, [x28, w15, uxtw #2]
    strh w11, [x13, w15, uxtw #1]
    add w15, w15, #1
flood_next:
    add x6, x6, #1
    cmp x6, #4
    b.lo flood_dir
    add w14, w14, #1
    cmp w14, w15
    b.lo flood
    tbnz w12, #31, fail             // a shelter with no robot in its maze

    ldrh w9, [x13, w12, uxtw #1]
    add x24, x24, x9
    cmp w9, w26
    csel w26, w9, w26, hi
    cmp w15, w25
    csel w25, w15, w25, hi
    adrp x9, starts@PAGE
    add x9, x9, starts@PAGEOFF
    strh w12, [x9, w23, uxtw #1]

    // Step table: moving into a wall leaves the robot where it is.
    adrp x3, steps@PAGE
    add x3, x3, steps@PAGEOFF
    mov w9, #GROUP_BYTES
    umaddl x3, w23, w9, x3
    mov w14, #0
step_cell:
    ldr w9, [x28, w14, uxtw #2]
    mov x6, #0
step_dir:
    ldr x10, [x7, x6, lsl #3]
    add x10, x9, x10
    ldrh w11, [x27, x10, lsl #1]
    tst w11, #(1 << UNSEEN_BIT)     // walls were never numbered
    csel w11, w14, w11, ne
    ldrh w8, [x13, w11, uxtw #1]
    orr w11, w11, w8, lsl #16
    str w11, [x3, x6, lsl #2]
    add x6, x6, #1
    cmp x6, #4
    b.lo step_dir
    add x3, x3, #16
    add w14, w14, #1
    cmp w14, w15
    b.lo step_cell
    add w23, w23, #1

scan_next:
    add x22, x22, #1
    b scan

scan_done:
    cbz w23, fail
    sub w9, w25, #1                 // bits = bit length of (most cells - 1)
    clz w9, w9
    mov w4, #32
    sub w4, w4, w9
    mul w9, w4, w23
    cmp w9, #64
    b.hi fail

    adrp x10, starts@PAGE           // maze 0 goes in the low bits
    add x10, x10, starts@PAGEOFF
    mov x2, #0
    mov w9, w23
5:  sub w9, w9, #1
    ldrh w11, [x10, w9, uxtw #1]
    lsl x2, x2, x4
    orr x2, x2, x11
    cbnz w9, 5b

    add x0, x19, x21
    mov x1, x24
    mov w3, w23
    mov w5, w26
    ldp x27, x28, [sp, #80]
    ldp x25, x26, [sp, #64]
    ldp x23, x24, [sp, #48]
    ldp x21, x22, [sp, #32]
    ldp x19, x20, [sp, #16]
    ldp x29, x30, [sp], #96
    ret

// search: A* over broadcast moves. x0 = start state, w1 = maze count,
// w2 = bits per maze, w3 = start heuristic, w4 = epoch.
// Returns x0 = fewest moves that put every robot on its shelter.
//
//   x19 table      x20 pool       x21 bucket heads   x22 steps
//   x23 steps end  x24 bits       x25 field mask     w26 epoch
//   w27 pool top   w28 current f
search:
    stp x29, x30, [sp, #-96]!
    mov x29, sp
    stp x19, x20, [sp, #16]
    stp x21, x22, [sp, #32]
    stp x23, x24, [sp, #48]
    stp x25, x26, [sp, #64]
    stp x27, x28, [sp, #80]

    adrp x19, table@PAGE
    add x19, x19, table@PAGEOFF
    adrp x20, pool@PAGE
    add x20, x20, pool@PAGEOFF
    adrp x21, heads@PAGE
    add x21, x21, heads@PAGEOFF
    adrp x22, steps@PAGE
    add x22, x22, steps@PAGEOFF
    mov w9, #GROUP_BYTES
    umaddl x23, w1, w9, x22
    mov w24, w2
    mov x25, #1
    lsl x25, x25, x24
    sub x25, x25, #1
    mov w26, w4
    mov w27, #1                     // pool entry 0 ends every list
    mov w28, w3

    mov x9, #0
1:  str wzr, [x21, x9, lsl #2]
    add x9, x9, #1
    cmp x9, #MAX_F
    b.lo 1b

    mov x5, x0
    mov w9, #0
    mov w6, w3
    bl relax

next_bucket:
    ldr w7, [x21, w28, uxtw #2]
    cbnz w7, pop
    add w28, w28, #1
    cmp w28, #MAX_F
    b.hs fail
    b next_bucket
pop:
    add x7, x20, x7, lsl #3
    ldp w10, w11, [x7]              // table slot, next entry
    str w11, [x21, w28, uxtw #2]
    add x10, x19, x10, lsl #4
    ldr x0, [x10]                   // x0 = state
    ldrh w1, [x10, #8]              // w1 = g
    ldrh w12, [x10, #10]
    add w12, w1, w12
    cmp w12, w28
    b.ne next_bucket                // superseded by a shorter path
    cmp w1, w28
    b.eq found                      // h = 0: every robot is sheltered

    add w9, w1, #1                  // w9 = g of every successor
    mov w2, #0                      // w2 = direction
expand:
    mov x3, x22                     // x3 = this maze's steps
    mov x4, #0                      // x4 = this maze's bit offset
    mov x5, #0                      // x5 = successor state
    mov w6, #0                      // w6 = successor heuristic
maze:
    lsr x7, x0, x4
    and x7, x7, x25
    add x7, x3, x7, lsl #4
    ldr w8, [x7, w2, uxtw #2]
    and w7, w8, #0xFFFF
    lsl x7, x7, x4
    orr x5, x5, x7
    lsr w8, w8, #16
    cmp w8, w6
    csel w6, w8, w6, hi
    add x4, x4, x24
    add x3, x3, #GROUP_BYTES
    cmp x3, x23
    b.lo maze
    cmp x5, x0                      // nobody could move
    b.eq 2f
    bl relax
2:  add w2, w2, #1
    cmp w2, #4
    b.lo expand
    b next_bucket

found:
    mov w0, w1
    ldp x27, x28, [sp, #80]
    ldp x25, x26, [sp, #64]
    ldp x23, x24, [sp, #48]
    ldp x21, x22, [sp, #32]
    ldp x19, x20, [sp, #16]
    ldp x29, x30, [sp], #96
    ret

// relax: offer state x5 with g = w9 and h = w6. Records it and queues it in
// bucket g + h unless it is already known at g or better.
// Leaf with search's globals; clobbers x10-x14.
relax:
    ldr x10, =HASH_MULT
    mul x10, x5, x10
    lsr x10, x10, #(64 - TABLE_BITS)
probe:
    add x11, x19, x10, lsl #4
    ldr w12, [x11, #12]
    cmp w12, w26
    b.ne claim                      // stale epoch: an empty slot
    ldr x12, [x11]
    cmp x12, x5
    b.eq improve
    add x10, x10, #1
    and x10, x10, #(TABLE_SIZE - 1)
    b probe
claim:
    str x5, [x11]
    strh w6, [x11, #10]
    str w26, [x11, #12]
    b record
improve:
    ldrh w12, [x11, #8]
    cmp w9, w12
    b.hs relax_done
record:
    strh w9, [x11, #8]
    add w12, w9, w6
    cmp w12, #MAX_F
    b.hs fail
    cmp w27, #POOL_SIZE
    b.hs fail
    ldr w13, [x21, w12, uxtw #2]
    add x14, x20, x27, lsl #3
    stp w10, w13, [x14]
    str w27, [x21, w12, uxtw #2]
    add w27, w27, #1
relax_done:
    ret
