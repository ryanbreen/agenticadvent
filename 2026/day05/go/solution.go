// Run: go run solution.go
package main

import (
	"fmt"
	"os"
	"strconv"
	"strings"
)

const maxDigits = 4

type button func(v int) int

func parseButton(s string) (button, error) {
	s = strings.Trim(s, "[]")
	switch {
	case s == "oct":
		return func(v int) int {
			n, _ := strconv.Atoi(strconv.FormatInt(int64(v), 8))
			return n
		}, nil
	case s == "bksp":
		return func(v int) int { return v / 10 }, nil
	case strings.Contains(s, "->"):
		from, to, _ := strings.Cut(s, "->")
		return func(v int) int {
			n, _ := strconv.Atoi(strings.ReplaceAll(strconv.Itoa(v), from, to))
			return n
		}, nil
	case strings.HasPrefix(s, "*"):
		a, err := strconv.Atoi(s[1:])
		return func(v int) int { return v * a }, err
	case strings.HasPrefix(s, "/"):
		a, err := strconv.Atoi(s[1:])
		return func(v int) int { return v / a }, err
	default:
		a, err := strconv.Atoi(s)
		return func(v int) int {
			if v == 0 {
				return a
			}
			n, _ := strconv.Atoi(strconv.Itoa(v) + s)
			return n
		}, err
	}
}

func readButtons() ([]button, error) {
	data, err := os.ReadFile("../input.txt")
	if err != nil {
		return nil, err
	}
	var buttons []button
	for _, f := range strings.Fields(string(data)) {
		b, err := parseButton(f)
		if err != nil {
			return nil, fmt.Errorf("button %q: %w", f, err)
		}
		buttons = append(buttons, b)
	}
	return buttons, nil
}

// reachable returns the sum of distinct values reachable from 0 using at most
// maxPresses presses (unbounded if negative). Presses that would exceed
// limit are no-ops when limit > 0.
func reachable(buttons []button, maxPresses, limit int) int {
	seen := map[int]struct{}{0: {}}
	sum := 0
	frontier := []int{0}
	for depth := 0; len(frontier) > 0 && (maxPresses < 0 || depth < maxPresses); depth++ {
		var next []int
		for _, v := range frontier {
			for _, b := range buttons {
				n := b(v)
				if limit > 0 && n >= limit {
					continue
				}
				if _, ok := seen[n]; !ok {
					seen[n] = struct{}{}
					sum += n
					next = append(next, n)
				}
			}
		}
		frontier = next
	}
	return sum
}

func main() {
	buttons, err := readButtons()
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
	limit := 1
	for range maxDigits {
		limit *= 10
	}
	fmt.Println("Part 1:", reachable(buttons, 3, 0))
	fmt.Println("Part 2:", reachable(buttons, -1, limit))
}
