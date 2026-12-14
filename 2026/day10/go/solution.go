// Run: go run solution.go
package main

import (
	"fmt"
	"math/bits"
	"os"
	"strings"
)

const unreachable = 1 << 30

// moves are the four step directions as (dx, dy).
var moves = [4][2]int{{0, -1}, {0, 1}, {-1, 0}, {1, 0}}

// room is one connected area of walkable tiles. Cells are numbered
// 0..len(goal)-1 and step[d][c] is where a robot on cell c ends up after
// moving in direction d (c itself when a wall is in the way).
type room struct {
	step   [4][]uint16
	goal   []bool
	robots []int
	nGoals int
}

func readRegions(path string) ([][]string, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return nil, err
	}
	var regions [][]string
	for _, block := range strings.Split(strings.TrimSpace(string(data)), "\n\n") {
		regions = append(regions, strings.Fields(block))
	}
	return regions, nil
}

// splitRooms flood-fills the grid into its connected rooms.
func splitRooms(grid []string) []*room {
	h, w := len(grid), len(grid[0])
	index := make([]int, h*w) // cell number within its room, or -1
	for i := range index {
		index[i] = -1
	}
	var rooms []*room
	for y := 0; y < h; y++ {
		for x := 0; x < w; x++ {
			if grid[y][x] == '#' || index[y*w+x] >= 0 {
				continue
			}
			r := &room{}
			cells := []int{y*w + x}
			index[y*w+x] = 0
			for i := 0; i < len(cells); i++ {
				p := cells[i]
				switch grid[p/w][p%w] {
				case '@':
					r.robots = append(r.robots, i)
				case 'S':
					r.nGoals++
				}
				r.goal = append(r.goal, grid[p/w][p%w] == 'S')
				for _, m := range moves {
					q := (p/w+m[1])*w + p%w + m[0]
					if grid[q/w][q%w] != '#' && index[q] < 0 {
						index[q] = len(cells)
						cells = append(cells, q)
					}
				}
			}
			for d, m := range moves {
				r.step[d] = make([]uint16, len(cells))
				for i, p := range cells {
					q := (p/w+m[1])*w + p%w + m[0]
					if grid[q/w][q%w] == '#' {
						q = p
					}
					r.step[d][i] = uint16(index[q])
				}
			}
			rooms = append(rooms, r)
		}
	}
	return rooms
}

// distances returns the shortest walking distance from cell src to every cell.
func (r *room) distances(src int) []int {
	dist := make([]int, len(r.goal))
	for i := range dist {
		dist[i] = unreachable
	}
	dist[src] = 0
	queue := []int{src}
	for len(queue) > 0 {
		c := queue[0]
		queue = queue[1:]
		for d := range moves {
			if n := int(r.step[d][c]); dist[n] == unreachable {
				dist[n] = dist[c] + 1
				queue = append(queue, n)
			}
		}
	}
	return dist
}

// assignRegion is the cheapest total walking distance that puts every robot
// on its own shelter. Robots and shelters of different rooms never interact,
// so each room is matched on its own with a bitmask DP over its shelters.
func assignRegion(rooms []*room) int {
	total := 0
	for _, r := range rooms {
		var shelters []int
		for c, g := range r.goal {
			if g {
				shelters = append(shelters, c)
			}
		}
		best := make([]int, 1<<len(shelters))
		for i := 1; i < len(best); i++ {
			best[i] = unreachable
		}
		for _, robot := range r.robots {
			dist := r.distances(robot)
			next := make([]int, len(best))
			for i := range next {
				next[i] = unreachable
			}
			for used, cost := range best {
				if cost == unreachable {
					continue
				}
				for s, c := range shelters {
					if used&(1<<s) == 0 && dist[c] != unreachable {
						next[used|1<<s] = min(next[used|1<<s], cost+dist[c])
					}
				}
			}
			best = next
		}
		cost := unreachable
		for used, c := range best {
			if bits.OnesCount(uint(used)) == len(r.robots) {
				cost = min(cost, c)
			}
		}
		total += cost
	}
	return total
}

func part1(regions [][]string) int {
	product := 1
	for _, grid := range regions {
		product *= assignRegion(splitRooms(grid))
	}
	return product
}

// stateSet is an open-addressing hash set of packed robot positions.
type stateSet struct {
	slots []uint64 // stored as state+1 so zero means empty
	count int
}

func newStateSet() *stateSet { return &stateSet{slots: make([]uint64, 1<<12)} }

func (s *stateSet) add(state uint64) bool {
	if s.count*2 >= len(s.slots) {
		s.grow()
	}
	mask := uint64(len(s.slots) - 1)
	for i := hash(state) & mask; ; i = (i + 1) & mask {
		switch s.slots[i] {
		case 0:
			s.slots[i] = state + 1
			s.count++
			return true
		case state + 1:
			return false
		}
	}
}

func (s *stateSet) grow() {
	old := s.slots
	s.slots = make([]uint64, len(old)*2)
	s.count = 0
	for _, v := range old {
		if v != 0 {
			s.add(v - 1)
		}
	}
}

func hash(x uint64) uint64 {
	x *= 0x9e3779b97f4a7c15
	return x ^ x>>32
}

// goalDistances returns, for every cell, the walking distance to the nearest
// shelter. It is an admissible estimate of the instructions a lone robot still
// needs, since a broadcast moves each robot at most one step.
func (r *room) goalDistances() []int {
	dist := make([]int, len(r.goal))
	var queue []int
	for c, g := range r.goal {
		dist[c] = unreachable
		if g {
			dist[c] = 0
			queue = append(queue, c)
		}
	}
	for len(queue) > 0 {
		c := queue[0]
		queue = queue[1:]
		for d := range moves {
			if n := int(r.step[d][c]); dist[n] == unreachable {
				dist[n] = dist[c] + 1
				queue = append(queue, n)
			}
		}
	}
	return dist
}

type node struct {
	state uint64
	steps int
}

// broadcastRegion is the fewest broadcast instructions that leave every robot
// on a shelter. It runs A* over the joint positions of all robots (one per
// room, packed into a uint64), estimating the remaining cost as the worst
// single-robot distance to a shelter.
func broadcastRegion(rooms []*room) (int, error) {
	shift := make([]uint, len(rooms))
	mask := make([]uint64, len(rooms))
	toGoal := make([][]int, len(rooms))
	var start uint64
	var used uint
	for i, r := range rooms {
		if len(r.robots) != 1 {
			return 0, fmt.Errorf("room %d has %d robots, want 1", i, len(r.robots))
		}
		width := uint(bits.Len(uint(len(r.goal) - 1)))
		shift[i], mask[i] = used, 1<<width-1
		used += width
		start |= uint64(r.robots[0]) << shift[i]
		toGoal[i] = r.goalDistances()
	}
	if used > 64 {
		return 0, fmt.Errorf("region needs %d bits of state", used)
	}

	estimate := func(state uint64) int {
		worst := 0
		for i := range rooms {
			worst = max(worst, toGoal[i][state>>shift[i]&mask[i]])
		}
		return worst
	}

	// open[f] holds the nodes whose steps plus estimate equal f. The estimate
	// is consistent, so a state's first expansion has its fewest steps.
	open := [][]node{{{start, 0}}}
	closed := newStateSet()
	for f := 0; f < len(open); f++ {
		for i := 0; i < len(open[f]); i++ {
			n := open[f][i]
			if !closed.add(n.state) {
				continue
			}
			if estimate(n.state) == 0 {
				return n.steps, nil
			}
			for d := range moves {
				var moved uint64
				for j, r := range rooms {
					cell := n.state >> shift[j] & mask[j]
					moved |= uint64(r.step[d][cell]) << shift[j]
				}
				cost := n.steps + 1 + estimate(moved)
				for len(open) <= cost {
					open = append(open, nil)
				}
				open[cost] = append(open[cost], node{moved, n.steps + 1})
			}
		}
		open[f] = nil
	}
	return 0, fmt.Errorf("no sequence reaches the shelters")
}

func part2(regions [][]string) (int, error) {
	product := 1
	for _, grid := range regions {
		steps, err := broadcastRegion(splitRooms(grid))
		if err != nil {
			return 0, err
		}
		product *= steps
	}
	return product, nil
}

func main() {
	regions, err := readRegions("../input.txt")
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
	fmt.Printf("Part 1: %d\n", part1(regions))
	answer, err := part2(regions)
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
	fmt.Printf("Part 2: %d\n", answer)
}
