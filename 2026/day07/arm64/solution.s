// Day 7: Lava Flows - ARM64 Assembly for macOS
//
// Every instruction is a linear equation over the unknown locations:
//   "Y is at x,y"           Y            = (x, y)
//   "Y is dx,dy from X"     Y - X        = (dx, dy)
//   "Z is between X and Y"  2Z - X - Y   = (0, 0)
// Names may be defined more than once, and some chains only close through
// those extra definitions (part 2's X hangs off a name that is never defined
// directly), so the whole system is solved by Gaussian elimination over the
// integers mod P = 2^31 - 1. Each equation is one dense row: columns 0 and 1
// hold the right-hand side (x and y), column 2 onwards one per location.
// Rows are reduced one at a time against the pivots found so far, and back
// substitution with every free column set to 0 yields a solution that agrees
// on every location the instructions actually pin down.
//
// Darwin arm64 passes printf varargs on the stack, one 8-byte slot each.

.global _main
.align 4

.equ P, 0x7fffffff                      // 2^31 - 1
.equ MINUS_ONE, P - 1
.equ BUFFER_SIZE, 65536
.equ TABLE_BITS, 11                     // name hash table: 2048 slots
.equ TABLE_SLOTS, 1 << TABLE_BITS
.equ MAX_COLS, 1024                     // 2 right-hand side + 1022 locations
.equ MAX_ROWS, 1024
.equ ROW_BYTES, MAX_COLS * 4

// Names packed as ((c1 << 5 | c2) << 5 | ...) with 'A' = 1
.equ KEY_SHOVEL, ((((19 << 5 | 8) << 5 | 15) << 5 | 22) << 5 | 5) << 5 | 12
.equ KEY_X, 24

// \wd = x16 mod P, for x16 < 2^63. Two Mersenne folds leave at most P + 2.
// Clobbers x16, x17.
.macro REDUCE wd
    and     x17, x16, #P
    add     x16, x17, x16, lsr #31
    and     x17, x16, #P
    add     x16, x17, x16, lsr #31
    mov     w17, #P
    subs    w17, w16, w17
    csel    \wd, w17, w16, hs
.endm

.section __DATA,__data
input_path: .asciz "../input.txt"
part1_fmt:  .asciz "Part 1: %lld,%lld\n"
part2_fmt:  .asciz "Part 2: %lld,%lld\n"

.section __DATA,__bss
.align 4
buffer:    .space BUFFER_SIZE
table:     .space TABLE_SLOTS * 8       // {u32 key (0 = empty), u32 column}
pivots:    .space MAX_COLS * 16         // {row*, u64 inverse of pivot entry}
solutions: .space MAX_COLS * 8          // {u32 x, u32 y} per column
.align 12
matrix:    .space MAX_ROWS * ROW_BYTES

.section __TEXT,__text

// Registers shared with the helpers:
//   x19 parse cursor         x21 name hash table     x23 column count
//   x22 current row          x26 pivot table
_main:
    stp     x29, x30, [sp, #-80]!
    mov     x29, sp
    stp     x19, x20, [sp, #16]
    stp     x21, x22, [sp, #32]
    stp     x23, x24, [sp, #48]
    stp     x25, x26, [sp, #64]

    adrp    x0, input_path@PAGE
    add     x0, x0, input_path@PAGEOFF
    mov     w1, #0                      // O_RDONLY
    bl      _open
    cmp     w0, #0
    b.lt    fail
    mov     w22, w0

    adrp    x19, buffer@PAGE
    add     x19, x19, buffer@PAGEOFF
    mov     x1, x19
    mov     x2, #BUFFER_SIZE
    bl      _read
    cmp     x0, #0
    b.le    fail
    add     x20, x19, x0
    mov     w0, w22
    bl      _close

    adrp    x21, table@PAGE
    add     x21, x21, table@PAGEOFF
    adrp    x25, matrix@PAGE
    add     x25, x25, matrix@PAGEOFF
    adrp    x26, pivots@PAGE
    add     x26, x26, pivots@PAGEOFF
    mov     w23, #2                     // first location column
    mov     x22, x25

parse_line:
    cmp     x19, x20
    b.hs    eliminate
    ldrb    w9, [x19]
    sub     w9, w9, #'A'
    cmp     w9, #25
    b.hi    next_char                   // blank line or stray byte

    bl      parse_name
    bl      lookup
    mov     w24, w0                     // column of the location being defined
    add     x19, x19, #4                // " is "
    ldrb    w9, [x19]
    cmp     w9, #'a'
    b.eq    def_at
    cmp     w9, #'b'
    b.eq    def_between

    // "<dx>,<dy> from NAME":  Y - NAME = (dx, dy)
    bl      parse_int
    str     w0, [x22]
    add     x19, x19, #1                // ","
    bl      parse_int
    str     w0, [x22, #4]
    add     x19, x19, #6                // " from "
    bl      parse_name
    bl      lookup
    mov     w1, #MINUS_ONE
    bl      add_coef
    mov     w1, #1
    b       finish_row

def_at:                                 // "at <x>,<y>":  Y = (x, y)
    add     x19, x19, #3
    bl      parse_int
    str     w0, [x22]
    add     x19, x19, #1
    bl      parse_int
    str     w0, [x22, #4]
    mov     w1, #1
    b       finish_row

def_between:                            // "between A and B":  2Z - A - B = 0
    add     x19, x19, #8
    bl      parse_name
    bl      lookup
    mov     w1, #MINUS_ONE
    bl      add_coef
    add     x19, x19, #5                // " and "
    bl      parse_name
    bl      lookup
    mov     w1, #MINUS_ONE
    bl      add_coef
    mov     w1, #2

finish_row:
    mov     w0, w24
    bl      add_coef
    add     x22, x22, #ROW_BYTES
next_char:
    add     x19, x19, #1                // newline (or skipped byte)
    b       parse_line

eliminate:
    mov     x24, x25
1:  cmp     x24, x22
    b.hs    2f
    mov     x0, x24
    bl      reduce_row
    add     x24, x24, #ROW_BYTES
    b       1b
2:  bl      back_substitute

    mov     w0, #(KEY_SHOVEL & 0xffff)
    movk    w0, #(KEY_SHOVEL >> 16), lsl #16
    adrp    x1, part1_fmt@PAGE
    add     x1, x1, part1_fmt@PAGEOFF
    bl      report

    mov     w0, #KEY_X
    adrp    x1, part2_fmt@PAGE
    add     x1, x1, part2_fmt@PAGEOFF
    bl      report

    mov     w0, #0
    b       done
fail:
    mov     w0, #1
done:
    ldp     x25, x26, [sp, #64]
    ldp     x23, x24, [sp, #48]
    ldp     x21, x22, [sp, #32]
    ldp     x19, x20, [sp, #16]
    ldp     x29, x30, [sp], #80
    ret

// report(w0 = key, x1 = format): print the solved coordinates of a name.
report:
    stp     x29, x30, [sp, #-32]!
    mov     x29, sp
    str     x19, [sp, #16]
    mov     x19, x1
    bl      lookup
    adrp    x8, solutions@PAGE
    add     x8, x8, solutions@PAGEOFF
    add     x8, x8, x0, lsl #3
    ldp     w0, w1, [x8]
    mov     w9, #P                      // residues above P/2 are negative
    sub     w10, w0, w9
    cmp     w0, w9, lsr #1
    csel    w0, w10, w0, hi
    sub     w10, w1, w9
    cmp     w1, w9, lsr #1
    csel    w1, w10, w1, hi
    sxtw    x0, w0
    sxtw    x1, w1
    sub     sp, sp, #16
    stp     x0, x1, [sp]
    mov     x0, x19
    bl      _printf
    add     sp, sp, #16
    ldr     x19, [sp, #16]
    ldp     x29, x30, [sp], #32
    ret

// parse_name: read [A-Z]+ at x19, advance x19. Returns packed key in w0.
parse_name:
    mov     w0, #0
1:  ldrb    w9, [x19]
    sub     w9, w9, #('A' - 1)
    sub     w10, w9, #1
    cmp     w10, #25
    b.hi    2f
    orr     w0, w9, w0, lsl #5
    add     x19, x19, #1
    b       1b
2:  ret

// parse_int: read [+-]?[0-9]+ at x19, advance x19. Returns the value mod P.
parse_int:
    ldrb    w9, [x19]
    cmp     w9, #'-'
    cset    w11, eq
    cmp     w9, #'+'
    ccmp    w11, #1, #4, ne             // Z set if a sign character is present
    cinc    x19, x19, eq
    mov     w0, #0
    mov     w12, #10
1:  ldrb    w9, [x19]
    sub     w9, w9, #'0'
    cmp     w9, #9
    b.hi    2f
    madd    w0, w0, w12, w9
    add     x19, x19, #1
    b       1b
2:  cbz     w11, 3f
    cbz     w0, 3f
    mov     w9, #P
    sub     w0, w9, w0
3:  ret

// lookup(w0 = key) -> w0 = column, assigning the next free column to a new name.
lookup:
    movz    w9, #0x79B1
    movk    w9, #0x9E37, lsl #16        // Fibonacci hashing
    mul     w9, w0, w9
    lsr     w9, w9, #(32 - TABLE_BITS)
1:  add     x10, x21, x9, lsl #3
    ldp     w11, w12, [x10]
    cbz     w11, 2f
    cmp     w11, w0
    b.eq    3f
    add     w9, w9, #1
    and     w9, w9, #(TABLE_SLOTS - 1)
    b       1b
2:  mov     w12, w23
    stp     w0, w12, [x10]
    add     w23, w23, #1
3:  mov     w0, w12
    ret

// add_coef(w0 = column, w1 = coefficient): current row[column] += coefficient.
add_coef:
    ldr     w9, [x22, x0, lsl #2]
    add     w9, w9, w1
    mov     w10, #P
    subs    w10, w9, w10
    csel    w9, w10, w9, hs
    str     w9, [x22, x0, lsl #2]
    ret

// inv_mod(w0) -> w0^(P-2) mod P, the multiplicative inverse.
inv_mod:
    mov     w1, w0
    mov     w0, #1
    movz    w2, #0xfffd
    movk    w2, #0x7fff, lsl #16        // P - 2
1:  tbz     w2, #0, 2f
    umull   x16, w0, w1
    REDUCE  w0
2:  umull   x16, w1, w1
    REDUCE  w1
    lsr     w2, w2, #1
    cbnz    w2, 1b
    ret

// row_axpy(x0 = dst, x1 = src, w2 = f, x3 = first column, x4 = end column):
// dst -= f * src over the right-hand side and columns [x3, x4).
row_axpy:
    mov     w9, #P
    sub     w2, w9, w2                  // -f
    mov     x5, #0
    mov     x6, #2                      // right-hand side first
1:  ldr     w10, [x1, x5, lsl #2]
    cbz     w10, 2f
    ldr     w11, [x0, x5, lsl #2]
    umaddl  x16, w10, w2, x11
    REDUCE  w11
    str     w11, [x0, x5, lsl #2]
2:  add     x5, x5, #1
    cmp     x5, x6
    b.lo    1b
    cmp     x6, x4
    b.eq    3f
    mov     x5, x3                      // then the location columns
    mov     x6, x4
    b       1b
3:  ret

// reduce_row(x0 = row): eliminate the row's entries against existing pivots,
// left to right, until it reaches a column with no pivot; that entry becomes
// the column's pivot. A row that reduces to nothing was redundant.
reduce_row:
    stp     x29, x30, [sp, #-48]!
    mov     x29, sp
    stp     x19, x20, [sp, #16]
    str     x21, [sp, #32]
    mov     x19, x0
    mov     x20, #2
1:  cmp     x20, x23
    b.hs    3f
    ldr     w21, [x19, x20, lsl #2]
    cbz     w21, 2f
    add     x9, x26, x20, lsl #4
    ldp     x1, x10, [x9]
    cbz     x1, 4f
    umull   x16, w21, w10               // factor = entry / pivot entry
    REDUCE  w2
    mov     x0, x19
    mov     x3, x20
    mov     x4, x23
    bl      row_axpy
2:  add     x20, x20, #1
    b       1b

4:  mov     w0, w21
    bl      inv_mod
    add     x9, x26, x20, lsl #4
    stp     x19, x0, [x9]
3:  ldr     x21, [sp, #32]
    ldp     x19, x20, [sp, #16]
    ldp     x29, x30, [sp], #48
    ret

// back_substitute: walk pivot columns right to left, solving
// value = (rhs - sum of row[k] * value[k] for k > column) / pivot entry.
// Free columns stay 0.
back_substitute:
    adrp    x8, solutions@PAGE
    add     x8, x8, solutions@PAGEOFF
    sub     x3, x23, #1
1:  cmp     x3, #2
    b.lo    6f
    add     x9, x26, x3, lsl #4
    ldp     x1, x2, [x9]                // row, inverse
    cbz     x1, 5f
    mov     x5, #0                      // sum for x
    mov     x6, #0                      // sum for y
    add     x4, x3, #1
2:  cmp     x4, x23
    b.hs    4f
    ldr     w10, [x1, x4, lsl #2]
    cbz     w10, 3f
    add     x11, x8, x4, lsl #3
    ldp     w12, w13, [x11]
    umaddl  x16, w10, w12, x5
    REDUCE  w5
    umaddl  x16, w10, w13, x6
    REDUCE  w6
3:  add     x4, x4, #1
    b       2b

4:  ldp     w10, w11, [x1]              // right-hand side
    mov     w9, #P
    sub     w5, w9, w5
    add     w5, w5, w10
    umull   x16, w5, w2
    REDUCE  w5
    sub     w6, w9, w6
    add     w6, w6, w11
    umull   x16, w6, w2
    REDUCE  w6
    add     x11, x8, x3, lsl #3
    stp     w5, w6, [x11]
5:  sub     x3, x3, #1
    b       1b
6:  ret
