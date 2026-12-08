// Run: go run solution.go
package main

import (
	"bufio"
	"fmt"
	"math"
	"os"
	"strconv"
	"strings"
)

const part2Offset = 100000000000000

type params struct {
	seed   string
	start  int
	length int
}

func readInput() (params, error) {
	file, err := os.Open("../input.txt")
	if err != nil {
		return params{}, err
	}
	defer file.Close()

	var p params
	scanner := bufio.NewScanner(file)
	for scanner.Scan() {
		key, value, ok := strings.Cut(scanner.Text(), ":")
		if !ok {
			continue
		}
		value = strings.TrimSpace(value)
		switch key {
		case "Seed":
			p.seed = value
		case "Password start":
			p.start, err = strconv.Atoi(value)
		case "Password length":
			p.length, err = strconv.Atoi(value)
		}
		if err != nil {
			return params{}, err
		}
	}
	return p, scanner.Err()
}

// lenAfter is the string length once step n has completed.
func lenAfter(seedLen, n int) int {
	return seedLen + n*(n+1)/2
}

// letterAt returns the letter at 0-based position pos of the fully extended
// string, tracing it back through the step that appended it.
func letterAt(seed string, pos int) byte {
	seedLen := len(seed)
	for pos >= seedLen {
		// Smallest step n whose resulting length exceeds pos.
		n := int((math.Sqrt(8*float64(pos-seedLen)+1) - 1) / 2)
		for lenAfter(seedLen, n) <= pos {
			n++
		}
		for n > 1 && lenAfter(seedLen, n-1) > pos {
			n--
		}
		k := pos - lenAfter(seedLen, n-1)
		// Step n copies indices n-1 .. 2n-2 in reverse order.
		pos = 2*n - 2 - k
	}
	return seed[pos]
}

func password(p params, start int) string {
	out := make([]byte, p.length)
	for i := range out {
		out[i] = letterAt(p.seed, start-1+i)
	}
	return string(out)
}

func main() {
	p, err := readInput()
	if err != nil {
		fmt.Fprintln(os.Stderr, "error:", err)
		os.Exit(1)
	}
	fmt.Println("Part 1:", password(p, p.start))
	fmt.Println("Part 2:", password(p, p.start+part2Offset))
}
