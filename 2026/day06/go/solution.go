// Run: go run solution.go
package main

import (
	"bufio"
	"fmt"
	"os"
	"strconv"
	"strings"
)

type point struct{ x, y int }

// readGraph parses the manual into an undirected adjacency list indexed by light ID.
func readGraph(path string) ([][]int, error) {
	file, err := os.Open(path)
	if err != nil {
		return nil, err
	}
	defer file.Close()

	adj := make([][]int, 1)
	link := func(a, b int) {
		for len(adj) <= max(a, b) {
			adj = append(adj, nil)
		}
		adj[a] = append(adj[a], b)
		adj[b] = append(adj[b], a)
	}

	scanner := bufio.NewScanner(file)
	for scanner.Scan() {
		line := strings.TrimSpace(scanner.Text())
		if line == "" {
			continue
		}
		head, rest, _ := strings.Cut(line, "-")
		id, err := strconv.Atoi(head)
		if err != nil {
			return nil, err
		}
		for _, field := range strings.Split(rest, ",") {
			other, err := strconv.Atoi(field)
			if err != nil {
				return nil, err
			}
			link(id, other)
		}
	}
	return adj, scanner.Err()
}

// bfs returns the distance from src to every light (-1 if unreachable).
func bfs(adj [][]int, src int) []int {
	dist := make([]int, len(adj))
	for i := range dist {
		dist[i] = -1
	}
	dist[src] = 0
	queue := []int{src}
	for len(queue) > 0 {
		cur := queue[0]
		queue = queue[1:]
		for _, next := range adj[cur] {
			if dist[next] < 0 {
				dist[next] = dist[cur] + 1
				queue = append(queue, next)
			}
		}
	}
	return dist
}

// corners returns the four degree-2 lights ordered so that c[0] is adjacent
// (along a side) to c[1] and c[3], and opposite c[2].
func corners(adj [][]int) [4]int {
	var found []int
	for id, n := range adj {
		if len(n) == 2 {
			found = append(found, id)
		}
	}
	d := bfs(adj, found[0])
	side := d[found[0]]
	for _, c := range found[1:] {
		if d[c] > side {
			side = d[c]
		}
	}
	// Opposite corner is the farthest; the other two are equidistant.
	var c [4]int
	c[0] = found[0]
	adjacent := make([]int, 0, 2)
	for _, id := range found[1:] {
		if d[id] == side {
			c[2] = id
		} else {
			adjacent = append(adjacent, id)
		}
	}
	c[1], c[3] = adjacent[0], adjacent[1]
	return c
}

// layout assigns grid coordinates (origin at corner c[0]) to every light and
// returns them with the grid size.
func layout(adj [][]int) ([]point, int) {
	c := corners(adj)
	d0, d1 := bfs(adj, c[0]), bfs(adj, c[1])
	span := d0[c[1]]
	pos := make([]point, len(adj))
	for id := 1; id < len(adj); id++ {
		if d0[id] < 0 {
			continue
		}
		pos[id] = point{(d0[id] - d1[id] + span) / 2, (d0[id] + d1[id] - span) / 2}
	}
	return pos, span + 1
}

func part1(pos []point, n int) int {
	mid := point{(n - 1) / 2, (n - 1) / 2}
	for id := 1; id < len(pos); id++ {
		if pos[id] == mid {
			return id
		}
	}
	return -1
}

func part2(pos []point, n int) string {
	targets := [3]point{{47, 30}, {29, 59}, {56, 35}}
	last := n - 1
	// The eight rotations and reflections of the square grid.
	transforms := [8]func(point) point{
		func(p point) point { return point{p.x, p.y} },
		func(p point) point { return point{last - p.x, p.y} },
		func(p point) point { return point{p.x, last - p.y} },
		func(p point) point { return point{last - p.x, last - p.y} },
		func(p point) point { return point{p.y, p.x} },
		func(p point) point { return point{last - p.y, p.x} },
		func(p point) point { return point{p.y, last - p.x} },
		func(p point) point { return point{last - p.y, last - p.x} },
	}
	for _, t := range transforms {
		base := t(pos[1])
		off := point{targets[0].x - base.x, targets[0].y - base.y}
		place := func(id int) point {
			p := t(pos[id])
			return point{p.x + off.x, p.y + off.y}
		}
		if place(2) == targets[1] && place(3) == targets[2] {
			p := place(2026)
			return fmt.Sprintf("%d,%d", p.x, p.y)
		}
	}
	return "no orientation"
}

func main() {
	adj, err := readGraph("../input.txt")
	if err != nil {
		fmt.Fprintln(os.Stderr, "error:", err)
		os.Exit(1)
	}
	pos, n := layout(adj)
	fmt.Println("Part 1:", part1(pos, n))
	fmt.Println("Part 2:", part2(pos, n))
}
