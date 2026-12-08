// Run: go run solution.go
package main

import (
	"fmt"
	"os"
	"strings"
)

const colors = "roygbv"

// dist is the distance from waypoint position from to the next waypoint of color to.
func dist(from, to int) int {
	return (to-from+5)%6 + 1
}

func part1(program string) int {
	pos, total := 0, 0
	for i := 0; i < len(program); i++ {
		to := strings.IndexByte(colors, program[i])
		total += dist(pos, to)
		pos = to
	}
	return total
}

func part2(program string) int {
	var counts [6]int
	for i := 0; i < len(program); i++ {
		counts[strings.IndexByte(colors, program[i])]++
	}

	pos, total := 0, 0
	for range program {
		best, bestDist := -1, 0
		for c, n := range counts {
			if d := dist(pos, c); n > 0 && d > bestDist {
				best, bestDist = c, d
			}
		}
		counts[best]--
		total += bestDist
		pos = best
	}
	return total
}

func main() {
	data, err := os.ReadFile("../input.txt")
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
	program := strings.TrimSpace(string(data))

	fmt.Println("Part 1:", part1(program))
	fmt.Println("Part 2:", part2(program))
}
