// Day 12: Unfathomable Workshop - ARM64 Assembly for macOS
//
// Every mundane room has one door in the middle of each wall, and in every
// recursive template only the middle room on each edge has a passage that
// leads out through that edge. So a block of rooms at any expansion level
// behaves like a single room with four doors (N, S, W, E). We describe a
// block by a 4x4 matrix of shortest door-to-door distances:
//   level 0: BFS inside the room's mundane grid
//   level k: Dijkstra over the template's grid of level k-1 blocks, where
//            nodes are (cell, door), a block's matrix gives the moves inside a
//            cell and stepping through a door into the neighbour costs 1.
// The final map is room T after eight expansions plus the mundane deployment,
// i.e. T at level 9; part 1 is its W-to-E distance.
//
// Build: make        Run: ./solution  (reads ../input.txt)

.global _main
.align 4

.equ O_RDONLY, 0
.equ BUFFER_SIZE, 65536
.equ MAX_N, 32                          // largest supported grid side
.equ MAX_CELLS, MAX_N * MAX_N
.equ MAX_NODES, MAX_CELLS * 4           // (cell, door) pairs
.equ HEAP_CAP, MAX_NODES * 4            // each node has at most 4 out-edges
.equ MAT_SIZE, 128                      // 4x4 int64 matrix, bytes
.equ LEVELS, 9                          // eight expansions + mundane deployment
.equ INF_BIT, 62
.equ INF, 1 << INF_BIT                  // "no path"; tested with tbnz
.equ DOOR_N, 0                          // doors: opposite door = door ^ 1
.equ DOOR_S, 1
.equ DOOR_W, 2
.equ DOOR_E, 3

.section __DATA,__data
.align 3
input_path: .asciz "../input.txt"
part1_fmt:  .asciz "Part 1: %lld\n"
part2_fmt:  .asciz "Part 2: %lld\n"

.section __DATA,__bss
.align 4
buffer:     .space BUFFER_SIZE
templates:  .space 128 * MAX_CELLS      // template grid per room name byte
mats_a:     .space 128 * MAT_SIZE       // door matrices per room name byte
mats_b:     .space 128 * MAT_SIZE
heap:       .space HEAP_CAP * 16        // (key, node) pairs, min-heap on key
dist:       .space MAX_NODES * 8
bfs_dist:   .space MAX_CELLS * 4
bfs_queue:  .space MAX_CELLS * 4
port_cell:  .space 4 * 8                // cell index of each door
grid_n:     .space 8                    // side of every grid
heap_len:   .space 8
room_count: .space 8
room_list:  .space 128                  // room name bytes in input order

.section __TEXT,__text

// ---------------------------------------------------------------------------
// main
// ---------------------------------------------------------------------------
_main:
    sub     sp, sp, #32
    stp     x29, x30, [sp, #16]
    add     x29, sp, #16
    stp     x19, x20, [sp]

    adrp    x0, input_path@PAGE
    add     x0, x0, input_path@PAGEOFF
    mov     w1, #O_RDONLY
    bl      _open
    sxtw    x19, w0
    tbnz    x19, #63, Lmain_fail

    mov     x20, #0                     // bytes read so far
Lmain_read:
    mov     x0, x19
    adrp    x1, buffer@PAGE
    add     x1, x1, buffer@PAGEOFF
    add     x1, x1, x20
    mov     x2, #BUFFER_SIZE
    sub     x2, x2, x20
    cbz     x2, Lmain_read_done
    bl      _read
    cmp     x0, #0
    b.le    Lmain_read_done
    add     x20, x20, x0
    b       Lmain_read
Lmain_read_done:
    mov     x0, x19
    bl      _close

    adrp    x0, buffer@PAGE
    add     x0, x0, buffer@PAGEOFF
    mov     x1, x20
    bl      parse

    sub     sp, sp, #16                 // printf varargs go on the stack
    bl      part1
    str     x0, [sp]
    adrp    x0, part1_fmt@PAGE
    add     x0, x0, part1_fmt@PAGEOFF
    bl      _printf

    bl      part2
    str     x0, [sp]
    adrp    x0, part2_fmt@PAGE
    add     x0, x0, part2_fmt@PAGEOFF
    bl      _printf
    add     sp, sp, #16

    mov     w0, #0
    b       Lmain_exit
Lmain_fail:
    mov     w0, #1
Lmain_exit:
    ldp     x19, x20, [sp]
    ldp     x29, x30, [sp, #16]
    add     sp, sp, #32
    ret

// ---------------------------------------------------------------------------
// part1: build door matrices level by level; return T's W-to-E distance.
// ---------------------------------------------------------------------------
part1:
    stp     x29, x30, [sp, #-64]!
    mov     x29, sp
    stp     x19, x20, [sp, #16]
    stp     x21, x22, [sp, #32]
    stp     x23, x24, [sp, #48]

    adrp    x19, mats_a@PAGE            // x19 = previous level
    add     x19, x19, mats_a@PAGEOFF
    adrp    x20, mats_b@PAGE            // x20 = level being built
    add     x20, x20, mats_b@PAGEOFF
    adrp    x21, room_list@PAGE
    add     x21, x21, room_list@PAGEOFF
    adrp    x9, room_count@PAGE
    ldr     x22, [x9, room_count@PAGEOFF]
    mov     x23, #1                     // level 0 came from parse
Lp1_level:
    mov     x24, #0
Lp1_room:
    ldrb    w0, [x21, x24]
    mov     x1, x19
    add     x2, x20, x0, lsl #7
    bl      block_dist
    add     x24, x24, #1
    cmp     x24, x22
    b.lo    Lp1_room
    mov     x9, x19                     // swap buffers
    mov     x19, x20
    mov     x20, x9
    add     x23, x23, #1
    cmp     x23, #LEVELS
    b.ls    Lp1_level

    mov     x9, #'T'
    add     x9, x19, x9, lsl #7
    ldr     x0, [x9, #(DOOR_W * 4 + DOOR_E) * 8]

    ldp     x23, x24, [sp, #48]
    ldp     x21, x22, [sp, #32]
    ldp     x19, x20, [sp, #16]
    ldp     x29, x30, [sp], #64
    ret

// part2: the final day's second star is free; nothing to compute.
part2:
    mov     x0, #0
    ret

// ---------------------------------------------------------------------------
// parse(x0 = buffer, x1 = length)
// For each room: record its name, copy its template, and fill its level-0
// door matrix (mats_a) by BFS over its mundane grid.
// ---------------------------------------------------------------------------
parse:
    stp     x29, x30, [sp, #-64]!
    mov     x29, sp
    stp     x19, x20, [sp, #16]
    stp     x21, x22, [sp, #32]
    stp     x23, x24, [sp, #48]

    mov     x19, x0                     // x19 = cursor
    add     x20, x0, x1                 // x20 = end
    mov     x21, #0                     // x21 = grid side, once known
Lparse_line:
    cmp     x19, x20
    b.hs    Lparse_done
    ldrb    w9, [x19]
    cmp     w9, #'R'
    b.eq    Lparse_room
    mov     x0, x19
    mov     x1, x20
    bl      next_line
    mov     x19, x0
    b       Lparse_line

Lparse_room:                            // Room "X":
    ldrb    w22, [x19, #6]
    adrp    x9, room_count@PAGE
    add     x9, x9, room_count@PAGEOFF
    ldr     x10, [x9]
    adrp    x11, room_list@PAGE
    add     x11, x11, room_list@PAGEOFF
    strb    w22, [x11, x10]
    add     x10, x10, #1
    str     x10, [x9]

    mov     x0, x19
    mov     x1, x20
    bl      next_line
    bl      skip_blank
    mov     x19, x0
    cbnz    x21, Lparse_copy
    bl      measure_grid
    mov     x21, x0

Lparse_copy:                            // template rows are N+1 bytes apart
    adrp    x23, templates@PAGE
    add     x23, x23, templates@PAGEOFF
    add     x23, x23, x22, lsl #10
    mov     x9, #0                      // row
Lparse_row:
    mov     x10, #0                     // col
Lparse_col:
    ldrb    w11, [x19, x10]
    strb    w11, [x23], #1
    add     x10, x10, #1
    cmp     x10, x21
    b.lo    Lparse_col
    add     x19, x19, x21
    add     x19, x19, #1
    add     x9, x9, #1
    cmp     x9, x21
    b.lo    Lparse_row

    mov     x0, x19
    mov     x1, x20
    bl      skip_blank
    mov     x19, x0
    mov     x1, x0
    mov     x0, x22
    bl      room_bfs
    madd    x19, x21, x21, x19          // skip N rows of N+1 bytes
    add     x19, x19, x21
    b       Lparse_line

Lparse_done:
    ldp     x23, x24, [sp, #48]
    ldp     x21, x22, [sp, #32]
    ldp     x19, x20, [sp, #16]
    ldp     x29, x30, [sp], #64
    ret

// next_line(x0 = p, x1 = end) -> x0 = start of the following line
next_line:
    cmp     x0, x1
    b.hs    Lnl_done
    ldrb    w9, [x0], #1
    cmp     w9, #'\n'
    b.ne    next_line
Lnl_done:
    ret

// skip_blank(x0 = p, x1 = end) -> x0 = first byte that is not '\n'
skip_blank:
    cmp     x0, x1
    b.hs    Lsb_done
    ldrb    w9, [x0]
    cmp     w9, #'\n'
    b.ne    Lsb_done
    add     x0, x0, #1
    b       skip_blank
Lsb_done:
    ret

// measure_grid(x0 = first template row) -> x0 = N
// Stores N in grid_n and the cell index of each door in port_cell.
measure_grid:
    mov     x9, #0
Lmg_len:
    ldrb    w10, [x0, x9]
    cmp     w10, #'\n'
    b.eq    Lmg_got
    add     x9, x9, #1
    b       Lmg_len
Lmg_got:
    adrp    x10, grid_n@PAGE
    str     x9, [x10, grid_n@PAGEOFF]
    lsr     x11, x9, #1                 // middle
    sub     x12, x9, #1                 // last row/col
    mul     x13, x11, x9                // middle row start
    adrp    x14, port_cell@PAGE
    add     x14, x14, port_cell@PAGEOFF
    madd    x15, x12, x9, x11
    add     x16, x13, x12
    stp     x11, x15, [x14]             // N: (0, mid)   S: (last, mid)
    stp     x13, x16, [x14, #16]        // W: (mid, 0)   E: (mid, last)
    mov     x0, x9
    ret

// step(x0 = cell, x1 = door) -> x0 = cell through that door, or -1 off grid
step:
    adrp    x9, grid_n@PAGE
    ldr     x9, [x9, grid_n@PAGEOFF]
    udiv    x10, x0, x9                 // row
    msub    x11, x10, x9, x0            // col
    sub     x12, x9, #1
    cmp     x1, #DOOR_S
    b.lo    Lstep_n
    b.eq    Lstep_s
    cmp     x1, #DOOR_W
    b.eq    Lstep_w
    cmp     x11, x12                    // DOOR_E
    b.eq    Lstep_off
    add     x0, x0, #1
    ret
Lstep_w:
    cbz     x11, Lstep_off
    sub     x0, x0, #1
    ret
Lstep_n:
    cbz     x10, Lstep_off
    sub     x0, x0, x9
    ret
Lstep_s:
    cmp     x10, x12
    b.eq    Lstep_off
    add     x0, x0, x9
    ret
Lstep_off:
    mov     x0, #-1
    ret

// ---------------------------------------------------------------------------
// room_bfs(x0 = room name, x1 = mundane grid, rows N+1 bytes apart)
// Fills the room's level-0 door matrix in mats_a.
// ---------------------------------------------------------------------------
room_bfs:
    stp     x29, x30, [sp, #-96]!
    mov     x29, sp
    stp     x19, x20, [sp, #16]
    stp     x21, x22, [sp, #32]
    stp     x23, x24, [sp, #48]
    stp     x25, x26, [sp, #64]
    stp     x27, x28, [sp, #80]

    adrp    x19, mats_a@PAGE            // x19 = output matrix
    add     x19, x19, mats_a@PAGEOFF
    add     x19, x19, x0, lsl #7
    mov     x20, x1                     // x20 = grid
    adrp    x9, grid_n@PAGE
    ldr     x21, [x9, grid_n@PAGEOFF]   // x21 = N
    adrp    x23, bfs_dist@PAGE          // x23 = distance per cell (-1 unseen)
    add     x23, x23, bfs_dist@PAGEOFF
    adrp    x24, bfs_queue@PAGE         // x24 = queue of cells
    add     x24, x24, bfs_queue@PAGEOFF
    mov     x22, #0                     // x22 = source door
Lbfs_source:
    mul     x9, x21, x21
    mov     w10, #-1
Lbfs_clear:
    subs    x9, x9, #1
    str     w10, [x23, x9, lsl #2]
    b.ne    Lbfs_clear

    adrp    x9, port_cell@PAGE
    add     x9, x9, port_cell@PAGEOFF
    ldr     x9, [x9, x22, lsl #3]
    str     wzr, [x23, x9, lsl #2]
    str     w9, [x24]
    mov     x25, #0                     // x25 = head
    mov     x26, #1                     // x26 = tail
Lbfs_pop:
    cmp     x25, x26
    b.hs    Lbfs_collect
    ldr     w27, [x24, x25, lsl #2]     // x27 = cell
    add     x25, x25, #1
    mov     x28, #0                     // x28 = direction
Lbfs_dir:
    mov     x0, x27
    mov     x1, x28
    bl      step
    tbnz    x0, #63, Lbfs_next
    ldr     w9, [x23, x0, lsl #2]
    tbz     w9, #31, Lbfs_next          // already seen
    udiv    x9, x0, x21                 // byte offset = cell + row
    add     x9, x0, x9
    ldrb    w9, [x20, x9]
    cmp     w9, #'.'
    b.ne    Lbfs_next
    ldr     w9, [x23, x27, lsl #2]
    add     w9, w9, #1
    str     w9, [x23, x0, lsl #2]
    str     w0, [x24, x26, lsl #2]
    add     x26, x26, #1
Lbfs_next:
    add     x28, x28, #1
    cmp     x28, #4
    b.lo    Lbfs_dir
    b       Lbfs_pop

Lbfs_collect:                           // row x22 of the matrix
    adrp    x9, port_cell@PAGE
    add     x9, x9, port_cell@PAGEOFF
    add     x10, x19, x22, lsl #5
    mov     x11, #0
    mov     x12, #INF
Lbfs_store:
    ldr     x13, [x9, x11, lsl #3]
    ldrsw   x13, [x23, x13, lsl #2]
    cmp     x13, #0
    csel    x13, x12, x13, lt
    str     x13, [x10, x11, lsl #3]
    add     x11, x11, #1
    cmp     x11, #4
    b.lo    Lbfs_store

    add     x22, x22, #1
    cmp     x22, #4
    b.lo    Lbfs_source

    ldp     x27, x28, [sp, #80]
    ldp     x25, x26, [sp, #64]
    ldp     x23, x24, [sp, #48]
    ldp     x21, x22, [sp, #32]
    ldp     x19, x20, [sp, #16]
    ldp     x29, x30, [sp], #96
    ret

// ---------------------------------------------------------------------------
// block_dist(x0 = room name, x1 = previous level matrices, x2 = output matrix)
// Dijkstra from each door of the room's template over (cell, door) nodes.
// ---------------------------------------------------------------------------
block_dist:
    stp     x29, x30, [sp, #-96]!
    mov     x29, sp
    stp     x19, x20, [sp, #16]
    stp     x21, x22, [sp, #32]
    stp     x23, x24, [sp, #48]
    stp     x25, x26, [sp, #64]
    stp     x27, x28, [sp, #80]

    adrp    x19, templates@PAGE         // x19 = template grid
    add     x19, x19, templates@PAGEOFF
    add     x19, x19, x0, lsl #10
    mov     x20, x1                     // x20 = previous level matrices
    mov     x21, x2                     // x21 = output matrix
    adrp    x23, dist@PAGE              // x23 = dist per node
    add     x23, x23, dist@PAGEOFF
    mov     x22, #0                     // x22 = source door
Lbd_source:
    adrp    x9, grid_n@PAGE
    ldr     x9, [x9, grid_n@PAGEOFF]
    mul     x9, x9, x9
    lsl     x9, x9, #2                  // node count
    mov     x10, #INF
Lbd_clear:
    subs    x9, x9, #1
    str     x10, [x23, x9, lsl #3]
    b.ne    Lbd_clear
    adrp    x9, heap_len@PAGE
    str     xzr, [x9, heap_len@PAGEOFF]

    adrp    x9, port_cell@PAGE
    add     x9, x9, port_cell@PAGEOFF
    ldr     x9, [x9, x22, lsl #3]
    mov     x0, #0
    add     x1, x22, x9, lsl #2
    bl      relax

Lbd_pop:
    adrp    x9, heap_len@PAGE
    ldr     x9, [x9, heap_len@PAGEOFF]
    cbz     x9, Lbd_collect
    bl      heap_pop
    ldr     x9, [x23, x1, lsl #3]
    cmp     x0, x9
    b.ne    Lbd_pop                     // stale entry
    mov     x25, x0                     // x25 = d
    mov     x24, x1                     // x24 = node

    and     x28, x24, #3                // x28 = door
    lsr     x24, x24, #2                // x24 = cell
    ldrb    w9, [x19, x24]              // moves inside this cell's block
    add     x27, x20, x9, lsl #7
    add     x27, x27, x28, lsl #5       // x27 = matrix row for this door
    mov     x26, #0                     // x26 = target door
Lbd_inner:
    ldr     x9, [x27, x26, lsl #3]
    tbnz    x9, #INF_BIT, Lbd_inner_next
    add     x0, x25, x9
    add     x1, x26, x24, lsl #2
    bl      relax
Lbd_inner_next:
    add     x26, x26, #1
    cmp     x26, #4
    b.lo    Lbd_inner

    mov     x0, x24                     // through the door into the neighbour
    mov     x1, x28
    bl      step
    tbnz    x0, #63, Lbd_pop
    eor     x1, x28, #1
    add     x1, x1, x0, lsl #2
    add     x0, x25, #1
    bl      relax
    b       Lbd_pop

Lbd_collect:                            // row x22 of the matrix
    adrp    x9, port_cell@PAGE
    add     x9, x9, port_cell@PAGEOFF
    add     x10, x21, x22, lsl #5
    mov     x11, #0
Lbd_store:
    ldr     x12, [x9, x11, lsl #3]
    add     x12, x11, x12, lsl #2
    ldr     x12, [x23, x12, lsl #3]
    str     x12, [x10, x11, lsl #3]
    add     x11, x11, #1
    cmp     x11, #4
    b.lo    Lbd_store

    add     x22, x22, #1
    cmp     x22, #4
    b.lo    Lbd_source

    ldp     x27, x28, [sp, #80]
    ldp     x25, x26, [sp, #64]
    ldp     x23, x24, [sp, #48]
    ldp     x21, x22, [sp, #32]
    ldp     x19, x20, [sp, #16]
    ldp     x29, x30, [sp], #96
    ret

// relax(x0 = distance, x1 = node): lower dist[node] and queue it if shorter.
relax:
    adrp    x9, dist@PAGE
    add     x9, x9, dist@PAGEOFF
    ldr     x10, [x9, x1, lsl #3]
    cmp     x0, x10
    b.hs    Lrelax_done
    str     x0, [x9, x1, lsl #3]
    b       heap_push
Lrelax_done:
    ret

// heap_push(x0 = key, x1 = node)
heap_push:
    adrp    x9, heap@PAGE
    add     x9, x9, heap@PAGEOFF
    adrp    x10, heap_len@PAGE
    add     x10, x10, heap_len@PAGEOFF
    ldr     x11, [x10]                  // x11 = hole index
    add     x12, x11, #1
    str     x12, [x10]
Lpush_up:
    cbz     x11, Lpush_place
    sub     x12, x11, #1
    lsr     x12, x12, #1                // parent
    add     x13, x9, x12, lsl #4
    ldp     x14, x15, [x13]
    cmp     x14, x0
    b.ls    Lpush_place
    add     x16, x9, x11, lsl #4
    stp     x14, x15, [x16]
    mov     x11, x12
    b       Lpush_up
Lpush_place:
    add     x16, x9, x11, lsl #4
    stp     x0, x1, [x16]
    ret

// heap_pop() -> x0 = smallest key, x1 = its node (heap must be non-empty)
heap_pop:
    adrp    x9, heap@PAGE
    add     x9, x9, heap@PAGEOFF
    adrp    x10, heap_len@PAGE
    add     x10, x10, heap_len@PAGEOFF
    ldr     x11, [x10]
    sub     x11, x11, #1                // x11 = new length
    str     x11, [x10]
    ldp     x0, x1, [x9]
    add     x12, x9, x11, lsl #4
    ldp     x2, x3, [x12]               // last entry sifts down from the root
    mov     x4, #0                      // hole index
Lpop_down:
    lsl     x5, x4, #1
    add     x5, x5, #1                  // left child
    cmp     x5, x11
    b.hs    Lpop_place
    add     x6, x9, x5, lsl #4
    ldr     x7, [x6]
    add     x8, x5, #1
    cmp     x8, x11
    b.hs    Lpop_cmp
    ldr     x12, [x6, #16]
    cmp     x12, x7
    b.hs    Lpop_cmp
    mov     x5, x8                      // right child is smaller
    mov     x7, x12
    add     x6, x6, #16
Lpop_cmp:
    cmp     x7, x2
    b.hs    Lpop_place
    ldp     x12, x13, [x6]
    add     x14, x9, x4, lsl #4
    stp     x12, x13, [x14]
    mov     x4, x5
    b       Lpop_down
Lpop_place:
    add     x14, x9, x4, lsl #4
    stp     x2, x3, [x14]
    ret
