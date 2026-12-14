// Run: go run solution.go
package main

import (
	"container/heap"
	"fmt"
	"math"
	"os"
	"strings"
)

const (
	top = iota
	left
	bottom
	right
)

const (
	rootRoom   = 'T'
	expansions = 8
)

// door is an opening on one side of a block; pos counts the room-wide
// doors along that side from the top or left.
type door struct{ side, pos int }

type link struct{ from, to door }

// block holds the shortest distance between every pair of connected
// boundary doors of a (recursively expanded) room.
type block map[link]int

type room struct{ recursive, mundane []string }

func parseRooms(text string) map[byte]room {
	rooms := make(map[byte]room)
	var name byte
	var grids [][]string
	var cur []string
	flush := func() {
		if cur != nil {
			grids = append(grids, cur)
			cur = nil
		}
		if name != 0 && len(grids) == 2 {
			rooms[name] = room{grids[0], grids[1]}
		}
	}
	for _, line := range strings.Split(text, "\n") {
		line = strings.TrimSpace(line)
		switch {
		case strings.HasPrefix(line, "Room "):
			flush()
			name, grids = line[6], nil
		case line == "":
			if cur != nil {
				grids = append(grids, cur)
				cur = nil
			}
		default:
			cur = append(cur, line)
		}
	}
	flush()
	return rooms
}

// roomBlock computes door-to-door distances inside one mundane room with a
// BFS from each of the four centre doors.
func roomBlock(m []string) block {
	n := len(m)
	mid := n / 2
	pts := [4][2]int{top: {0, mid}, left: {mid, 0}, bottom: {n - 1, mid}, right: {mid, n - 1}}
	b := make(block)
	for from, p := range pts {
		dist := map[[2]int]int{p: 0}
		queue := [][2]int{p}
		for len(queue) > 0 {
			cur := queue[0]
			queue = queue[1:]
			for _, d := range [][2]int{{1, 0}, {-1, 0}, {0, 1}, {0, -1}} {
				next := [2]int{cur[0] + d[0], cur[1] + d[1]}
				if next[0] < 0 || next[1] < 0 || next[0] >= n || next[1] >= n || m[next[0]][next[1]] != '.' {
					continue
				}
				if _, seen := dist[next]; !seen {
					dist[next] = dist[cur] + 1
					queue = append(queue, next)
				}
			}
		}
		for to, q := range pts {
			if d, ok := dist[q]; ok && to != from {
				b[link{door{from, 0}, door{to, 0}}] = d
			}
		}
	}
	return b
}

// node is a door of one sub-block inside the grid being assembled.
type node struct {
	r, c int
	door
}

type edge struct {
	to node
	w  int
}

type item struct {
	n node
	d int
}

type queue []item

func (q queue) Len() int           { return len(q) }
func (q queue) Less(i, j int) bool { return q[i].d < q[j].d }
func (q queue) Swap(i, j int)      { q[i], q[j] = q[j], q[i] }
func (q *queue) Push(x any)        { *q = append(*q, x.(item)) }
func (q *queue) Pop() any {
	old := *q
	x := old[len(old)-1]
	*q = old[:len(old)-1]
	return x
}

// expand builds the block for a room whose recursive grid is rec, given the
// blocks of its sub-rooms, each width rooms wide.
func expand(rec []string, blocks map[byte]block, width int) block {
	n := len(rec)
	adj := make(map[node][]edge)
	live := make(map[[2]int]map[door]bool)
	for r := range n {
		for c := range n {
			set := make(map[door]bool)
			for l, d := range blocks[rec[r][c]] {
				set[l.from] = true
				adj[node{r, c, l.from}] = append(adj[node{r, c, l.from}], edge{node{r, c, l.to}, d})
			}
			live[[2]int{r, c}] = set
		}
	}
	// Doors of adjacent sub-blocks line up and are one step apart.
	for r := range n {
		for c := range n {
			for d := range live[[2]int{r, c}] {
				var nr, nc, facing int
				switch {
				case d.side == bottom && r+1 < n:
					nr, nc, facing = r+1, c, top
				case d.side == right && c+1 < n:
					nr, nc, facing = r, c+1, left
				default:
					continue
				}
				other := door{facing, d.pos}
				if live[[2]int{nr, nc}][other] {
					a, b := node{r, c, d}, node{nr, nc, other}
					adj[a] = append(adj[a], edge{b, 1})
					adj[b] = append(adj[b], edge{a, 1})
				}
			}
		}
	}

	var outer []node
	for p, set := range live {
		r, c := p[0], p[1]
		for d := range set {
			if d.side == top && r == 0 || d.side == bottom && r == n-1 ||
				d.side == left && c == 0 || d.side == right && c == n-1 {
				outer = append(outer, node{r, c, d})
			}
		}
	}
	name := func(o node) door {
		if o.side == top || o.side == bottom {
			return door{o.side, o.c*width + o.pos}
		}
		return door{o.side, o.r*width + o.pos}
	}

	result := make(block)
	for _, src := range outer {
		dist := map[node]int{src: 0}
		q := &queue{{src, 0}}
		for q.Len() > 0 {
			it := heap.Pop(q).(item)
			if it.d > dist[it.n] {
				continue
			}
			for _, e := range adj[it.n] {
				if d, ok := dist[e.to]; !ok || it.d+e.w < d {
					dist[e.to] = it.d + e.w
					heap.Push(q, item{e.to, it.d + e.w})
				}
			}
		}
		for _, dst := range outer {
			if d, ok := dist[dst]; ok && dst != src {
				result[link{name(src), name(dst)}] = d
			}
		}
	}
	return result
}

func part1(rooms map[byte]room) int {
	blocks := make(map[byte]block, len(rooms))
	for name, r := range rooms {
		blocks[name] = roomBlock(r.mundane)
	}
	width := 1
	for range expansions + 1 {
		next := make(map[byte]block, len(rooms))
		for name, r := range rooms {
			next[name] = expand(r.recursive, blocks, width)
		}
		blocks = next
		width *= len(rooms[rootRoom].recursive)
	}
	best := math.MaxInt
	for l, d := range blocks[rootRoom] {
		if l.from.side == left && l.to.side == right {
			best = min(best, d)
		}
	}
	return best
}

func part2() int {
	return 0
}

func main() {
	data, err := os.ReadFile("../input.txt")
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
	rooms := parseRooms(string(data))
	fmt.Printf("Part 1: %d\n", part1(rooms))
	fmt.Printf("Part 2: %d\n", part2())
}
