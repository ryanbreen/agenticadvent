// Day 1: Dusty Shed - ARM64 assembly for macOS
// Tally every container ID, then multiply the three most common IDs (part 1)
// and the three least common IDs (part 2).
// Build: make    Run: ./solution  (reads ../input.txt)

.global _main
.align 4

.equ O_RDONLY, 0
.equ BUFFER_SIZE, 65536
.equ ID_LIMIT, 1000                 // IDs are three-digit numbers

.section __TEXT,__cstring
input_path: .asciz "../input.txt"
part1_fmt:  .asciz "Part 1: %lld\n"
part2_fmt:  .asciz "Part 2: %lld\n"

.section __DATA,__bss
.align 3
buffer: .space BUFFER_SIZE
counts: .space ID_LIMIT * 4         // one 32-bit tally per ID

.section __TEXT,__text

_main:
    stp     x29, x30, [sp, #-48]!
    mov     x29, sp
    stp     x19, x20, [sp, #16]
    str     x21, [sp, #32]
    sub     sp, sp, #16             // outgoing slot: printf varargs go on the stack

    // Read the whole input, leaving room for a sentinel newline.
    adrp    x0, input_path@PAGE
    add     x0, x0, input_path@PAGEOFF
    mov     w1, #O_RDONLY
    bl      _open
    tbnz    w0, #31, fail
    mov     w19, w0                 // fd
    adrp    x20, buffer@PAGE
    add     x20, x20, buffer@PAGEOFF
    mov     x1, x20
    mov     x2, #(BUFFER_SIZE - 1)
    bl      _read
    mov     x21, x0                 // bytes read
    mov     w0, w19
    bl      _close
    cmp     x21, #0
    b.le    fail

    // A trailing newline guarantees the last ID is flushed by the delimiter path.
    mov     w14, #'\n'
    strb    w14, [x20, x21]
    add     x10, x20, x21
    add     x10, x10, #1            // end of data

    // ---- Tally IDs: counts[id]++ ----
    adrp    x9, counts@PAGE
    add     x9, x9, counts@PAGEOFF
    mov     w11, #0                 // number being parsed
    mov     w12, #0                 // nonzero while inside a number
    mov     w13, #10
parse:
    cmp     x20, x10
    b.hs    scan
    ldrb    w14, [x20], #1
    sub     w14, w14, #'0'
    cmp     w14, #9
    b.hi    delimiter
    madd    w11, w11, w13, w14
    mov     w12, #1
    b       parse
delimiter:
    cbz     w12, parse
    cmp     w11, #ID_LIMIT
    b.hs    fail
    ldr     w15, [x9, x11, lsl #2]
    add     w15, w15, #1
    str     w15, [x9, x11, lsl #2]
    mov     w11, #0
    mov     w12, #0
    b       parse

    // ---- One pass over the tallies, keeping the top three and bottom three ----
    // Most common:  (w1,w2) >= (w3,w4) >= (w5,w6)   as (count, id)
    // Least common: (w7,w8) <= (w10,w11) <= (w12,w13)
scan:
    mov     w1, #0
    mov     w3, #0
    mov     w5, #0
    mov     w7, #-1
    mov     w10, #-1
    mov     w12, #-1
    mov     w14, #0                 // id
scan_loop:
    ldr     w15, [x9, x14, lsl #2]
    cbz     w15, scan_next          // ID absent from the list

    cmp     w15, w5
    b.ls    least
    cmp     w15, w3
    b.ls    1f
    mov     w5, w3
    mov     w6, w4
    cmp     w15, w1
    b.ls    2f
    mov     w3, w1
    mov     w4, w2
    mov     w1, w15
    mov     w2, w14
    b       least
2:  mov     w3, w15
    mov     w4, w14
    b       least
1:  mov     w5, w15
    mov     w6, w14

least:
    cmp     w15, w12
    b.hs    scan_next
    cmp     w15, w10
    b.hs    3f
    mov     w12, w10
    mov     w13, w11
    cmp     w15, w7
    b.hs    4f
    mov     w10, w7
    mov     w11, w8
    mov     w7, w15
    mov     w8, w14
    b       scan_next
4:  mov     w10, w15
    mov     w11, w14
    b       scan_next
3:  mov     w12, w15
    mov     w13, w14

scan_next:
    add     w14, w14, #1
    cmp     w14, #ID_LIMIT
    b.lo    scan_loop

    cmn     w12, #1                 // fewer than three distinct IDs
    b.eq    fail

    umull   x19, w2, w4
    mul     x19, x19, x6
    umull   x20, w8, w11
    mul     x20, x20, x13

    str     x19, [sp]
    adrp    x0, part1_fmt@PAGE
    add     x0, x0, part1_fmt@PAGEOFF
    bl      _printf
    str     x20, [sp]
    adrp    x0, part2_fmt@PAGE
    add     x0, x0, part2_fmt@PAGEOFF
    bl      _printf

    mov     w0, #0
    b       done
fail:
    mov     w0, #1
done:
    add     sp, sp, #16
    ldr     x21, [sp, #32]
    ldp     x19, x20, [sp, #16]
    ldp     x29, x30, [sp], #48
    ret
