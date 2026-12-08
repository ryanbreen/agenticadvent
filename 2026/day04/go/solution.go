// Run: go run solution.go
package main

import (
	"bufio"
	"fmt"
	"os"
	"strings"
)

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

// shortestPeriod returns the smallest p such that some pattern of length p,
// repeated, matches every known color in the barcode ('?' matches anything).
func shortestPeriod(code string, slots []byte) int {
	for p := 1; p < len(code); p++ {
		clear(slots[:p])
		if fits(code, slots[:p]) {
			return p
		}
	}
	return max(len(code), 1)
}

// fits reports whether all known colors landing on the same slot agree.
func fits(code string, slots []byte) bool {
	p := len(slots)
	for i := 0; i < len(code); i++ {
		c := code[i]
		if c == '?' {
			continue
		}
		s := &slots[i%p]
		if *s == 0 {
			*s = c
		} else if *s != c {
			return false
		}
	}
	return true
}

func main() {
	lines, err := readInput()
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}

	whole := strings.Join(lines, "")
	slots := make([]byte, len(whole))

	total := 0
	for _, line := range lines {
		total += shortestPeriod(line, slots)
	}

	fmt.Printf("Part 1: %d\n", total)
	fmt.Printf("Part 2: %d\n", shortestPeriod(whole, slots))
}
