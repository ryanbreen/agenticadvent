// Run: go run solution.go
package main

import (
	"bufio"
	"fmt"
	"math/bits"
	"os"
	"strings"
)

// Direction bits; the opposite of d is d^2.
const (
	up = 1 << iota
	right
	down
	left
)

var (
	dr = [4]int{-1, 0, 1, 0}
	dc = [4]int{0, 1, 0, -1}

	shapeMask = map[byte]uint8{
		'|': up | down, '-': left | right,
		'F': right | down, '7': down | left,
		'L': up | right, 'J': up | left,
	}
	shapes = [...]uint8{
		up | down, left | right,
		right | down, down | left,
		up | right, up | left,
	}
	baseTime = map[uint8]int{
		up | down: 2, left | right: 3,
		right | down: 5, down | left: 7,
		up | right: 11, up | left: 13,
	}
)

// board tracks, per cell, the directions that are still possible and the
// directions already known to be connected.
type board struct {
	rows, cols int
	wall       []bool
	can, must  []uint8
	cands      []uint8 // per-cell bitset of possible shapes
	queue      []int
}

func readInput() ([]string, error) {
	file, err := os.Open("../input.txt")
	if err != nil {
		return nil, err
	}
	defer file.Close()

	var lines []string
	scanner := bufio.NewScanner(file)
	for scanner.Scan() {
		if line := strings.TrimSpace(scanner.Text()); line != "" {
			lines = append(lines, line)
		}
	}
	return lines, scanner.Err()
}

func newBoard(lines []string) *board {
	b := &board{rows: len(lines), cols: len(lines[0])}
	n := b.rows * b.cols
	b.wall = make([]bool, n)
	b.can = make([]uint8, n)
	b.must = make([]uint8, n)
	b.cands = make([]uint8, n)
	for r, line := range lines {
		for c := 0; c < b.cols; c++ {
			b.wall[r*b.cols+c] = line[c] == '#'
		}
	}
	for r, line := range lines {
		for c := 0; c < b.cols; c++ {
			i := r*b.cols + c
			if b.wall[i] {
				continue
			}
			for d := 0; d < 4; d++ {
				if b.neighbor(i, d) >= 0 {
					b.can[i] |= 1 << d
				}
			}
			for s, m := range shapes {
				if m&^b.can[i] == 0 && (line[c] == '.' || shapeMask[line[c]] == m) {
					b.cands[i] |= 1 << s
				}
			}
			if m, ok := shapeMask[line[c]]; ok {
				b.can[i] &= m
			}
			b.queue = append(b.queue, i)
		}
	}
	return b
}

// neighbor returns the open cell next to i in direction d, or -1.
func (b *board) neighbor(i, d int) int {
	r, c := i/b.cols+dr[d], i%b.cols+dc[d]
	if r < 0 || r >= b.rows || c < 0 || c >= b.cols || b.wall[r*b.cols+c] {
		return -1
	}
	return r*b.cols + c
}

func (b *board) clone() *board {
	nb := *b
	nb.can = append([]uint8(nil), b.can...)
	nb.must = append([]uint8(nil), b.must...)
	nb.queue = nil
	return &nb
}

// propagate applies the "exactly two connections" rule until nothing changes.
// It reports false on contradiction.
func (b *board) propagate() bool {
	for len(b.queue) > 0 {
		i := b.queue[len(b.queue)-1]
		b.queue = b.queue[:len(b.queue)-1]
		can, must := b.can[i], b.must[i]
		if bits.OnesCount8(can) < 2 || bits.OnesCount8(must) > 2 || must&^can != 0 {
			return false
		}
		if bits.OnesCount8(can) == 2 && must != can {
			for d := 0; d < 4; d++ {
				if can&(1<<d) != 0 && !b.force(i, d) {
					return false
				}
			}
		} else if bits.OnesCount8(must) == 2 && can != must {
			for d := 0; d < 4; d++ {
				if can&^must&(1<<d) != 0 && !b.remove(i, d) {
					return false
				}
			}
		}
	}
	return true
}

func (b *board) force(i, d int) bool {
	j := b.neighbor(i, d)
	if j < 0 || b.can[i]&(1<<d) == 0 || b.can[j]&(1<<(d^2)) == 0 {
		return false
	}
	if b.must[i]&(1<<d) == 0 {
		b.must[i] |= 1 << d
		b.must[j] |= 1 << (d ^ 2)
		b.queue = append(b.queue, i, j)
	}
	return true
}

func (b *board) remove(i, d int) bool {
	if b.must[i]&(1<<d) != 0 {
		return false
	}
	if b.can[i]&(1<<d) != 0 {
		b.can[i] &^= 1 << d
		b.queue = append(b.queue, i)
		if j := b.neighbor(i, d); j >= 0 {
			if b.must[j]&(1<<(d^2)) != 0 {
				return false
			}
			b.can[j] &^= 1 << (d ^ 2)
			b.queue = append(b.queue, j)
		}
	}
	return true
}

// arcConsistent narrows each cell's candidate shapes (a bitset over shapes)
// until every candidate agrees with some candidate of each neighbor about
// whether the shared edge is a connection. It reports false on contradiction.
func (b *board) arcConsistent() bool {
	for changed := true; changed; {
		changed = false
		for i, cands := range b.cands {
			if b.wall[i] {
				continue
			}
			for s := range shapes {
				if cands&(1<<s) == 0 {
					continue
				}
				for d := 0; d < 4; d++ {
					j := b.neighbor(i, d)
					if j < 0 {
						continue
					}
					want := shapes[s]&(1<<d) != 0
					supported := false
					for t := range shapes {
						if b.cands[j]&(1<<t) != 0 && (shapes[t]&(1<<(d^2)) != 0) == want {
							supported = true
							break
						}
					}
					if !supported {
						b.cands[i] &^= 1 << s
						changed = true
						break
					}
				}
			}
			if b.cands[i] == 0 {
				return false
			}
		}
	}
	return true
}

// printTime scores every cell whose shape is fully determined.
func (b *board) printTime() int {
	total := 0
	for i, can := range b.can {
		if b.wall[i] || bits.OnesCount8(can) != 2 {
			continue
		}
		r, c := i/b.cols, i%b.cols
		total += baseTime[can] * (1 + r + 1000*c)
	}
	return total
}

// next follows the forced connection out of cur that does not lead back to
// prev, or returns -1 if there is none.
func (b *board) next(cur, prev int) int {
	for d := 0; d < 4; d++ {
		if b.must[cur]&(1<<d) != 0 {
			if j := b.neighbor(cur, d); j != prev {
				return j
			}
		}
	}
	return -1
}

// breakLoops applies the single-circuit rule to the forced chains: a chain
// that has closed on itself must cover every open cell, and an open chain may
// not be joined end to end unless it covers every open cell. It returns
// whether it removed a connection, and false in ok on contradiction.
func (b *board) breakLoops() (changed, ok bool) {
	open := 0
	for i := range b.can {
		if !b.wall[i] {
			open++
		}
	}
	seen := make([]bool, len(b.can))
	for s := range b.can {
		if b.wall[s] || seen[s] || bits.OnesCount8(b.must[s]) != 1 {
			continue
		}
		length, prev, cur := 1, -1, s
		seen[s] = true
		for {
			nxt := b.next(cur, prev)
			if nxt < 0 {
				break
			}
			prev, cur = cur, nxt
			seen[cur] = true
			length++
		}
		if length == open {
			continue
		}
		for d := 0; d < 4; d++ {
			if b.can[s]&^b.must[s]&(1<<d) != 0 && b.neighbor(s, d) == cur {
				if !b.remove(s, d) {
					return false, false
				}
				changed = true
			}
		}
	}
	for s := range b.can {
		if b.wall[s] || seen[s] || bits.OnesCount8(b.must[s]) != 2 {
			continue
		}
		length, prev, cur := 0, -1, s
		for {
			seen[cur] = true
			length++
			prev, cur = cur, b.next(cur, prev)
			if cur == s {
				break
			}
		}
		if length != open {
			return false, false
		}
	}
	return changed, true
}

// settle runs propagation and loop pruning to a fixed point.
func (b *board) settle() bool {
	for {
		if !b.propagate() {
			return false
		}
		changed, ok := b.breakLoops()
		if !ok {
			return false
		}
		if !changed {
			return true
		}
	}
}

// probe drops every connection whose assumption leads to a contradiction.
// It reports false if the board itself is contradictory.
func (b *board) probe() bool {
	for changed := true; changed; {
		changed = false
		for i := range b.can {
			for d := 0; d < 4; d++ {
				if b.wall[i] || b.can[i]&^b.must[i]&(1<<d) == 0 {
					continue
				}
				trial := b.clone()
				if trial.force(i, d) && trial.settle() {
					continue
				}
				if !b.remove(i, d) || !b.settle() {
					return false
				}
				changed = true
			}
		}
	}
	return true
}

// solve searches for a single closed circuit through every open cell.
func (b *board) solve() *board {
	if !b.settle() || !b.probe() {
		return nil
	}
	for i, can := range b.can {
		if b.wall[i] || bits.OnesCount8(can) == 2 {
			continue
		}
		for d := 0; d < 4; d++ {
			if can&(1<<d) == 0 || b.must[i]&(1<<d) != 0 {
				continue
			}
			with := b.clone()
			if with.force(i, d) {
				if res := with.solve(); res != nil {
					return res
				}
			}
			if !b.remove(i, d) {
				return nil
			}
			return b.solve()
		}
	}
	return b
}

func part1(lines []string) int {
	b := newBoard(lines)
	if !b.arcConsistent() {
		return 0
	}
	total := 0
	for i, cands := range b.cands {
		if !b.wall[i] && bits.OnesCount8(cands) == 1 {
			shape := shapes[bits.TrailingZeros8(cands)]
			total += baseTime[shape] * (1 + i/b.cols + 1000*(i%b.cols))
		}
	}
	return total
}

func part2(lines []string) int {
	b := newBoard(lines)
	if res := b.solve(); res != nil {
		return res.printTime()
	}
	return 0
}

func main() {
	lines, err := readInput()
	if err != nil {
		fmt.Fprintln(os.Stderr, "Error reading input:", err)
		os.Exit(1)
	}
	fmt.Println("Part 1:", part1(lines))
	fmt.Println("Part 2:", part2(lines))
}
