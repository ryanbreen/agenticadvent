// Run: go run solution.go
package main

import (
	"bufio"
	"fmt"
	"os"
)

type grid struct {
	cells [][]bool
	size  int
}

func readInput() (*grid, error) {
	file, err := os.Open("../input.txt")
	if err != nil {
		return nil, err
	}
	defer file.Close()

	var cells [][]bool
	scanner := bufio.NewScanner(file)
	for scanner.Scan() {
		line := scanner.Text()
		if line == "" {
			continue
		}
		row := make([]bool, len(line))
		for i := 0; i < len(line); i++ {
			row[i] = line[i] == '#'
		}
		cells = append(cells, row)
	}
	if err := scanner.Err(); err != nil {
		return nil, err
	}
	return &grid{cells: cells, size: len(cells)}, nil
}

func (g *grid) tree(x, y int) bool {
	return x >= 0 && y >= 0 && y < g.size && x < len(g.cells[y]) && g.cells[y][x]
}

// count returns the squares found; with rotated false only axis-aligned
// squares are counted. Each square is counted once, via the unique edge
// vector (a, b) with a > 0 and b >= 0 among its four rotations.
func (g *grid) count(rotated bool) int {
	total := 0
	for y, row := range g.cells {
		for x, ok := range row {
			if !ok {
				continue
			}
			for a := 1; a < g.size; a++ {
				maxB := 0
				if rotated {
					maxB = g.size
				}
				for b := 0; b <= maxB; b++ {
					if g.tree(x+a, y+b) &&
						g.tree(x+a-b, y+b+a) &&
						g.tree(x-b, y+a) {
						total++
					}
				}
			}
		}
	}
	return total
}

func main() {
	g, err := readInput()
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
	fmt.Printf("Part 1: %d\n", g.count(false))
	fmt.Printf("Part 2: %d\n", g.count(true))
}
