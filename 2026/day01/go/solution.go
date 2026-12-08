// Run: go run solution.go
package main

import (
	"bufio"
	"fmt"
	"os"
	"sort"
	"strconv"
	"strings"
)

type entry struct {
	id, count int
}

func readCounts(path string) ([]entry, error) {
	f, err := os.Open(path)
	if err != nil {
		return nil, err
	}
	defer f.Close()

	counts := make(map[int]int)
	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		line := strings.TrimSpace(scanner.Text())
		if line == "" {
			continue
		}
		id, err := strconv.Atoi(line)
		if err != nil {
			return nil, err
		}
		counts[id]++
	}
	if err := scanner.Err(); err != nil {
		return nil, err
	}

	entries := make([]entry, 0, len(counts))
	for id, c := range counts {
		entries = append(entries, entry{id, c})
	}
	return entries, nil
}

func productOfFirstThree(entries []entry, less func(a, b entry) bool) int {
	sort.Slice(entries, func(i, j int) bool { return less(entries[i], entries[j]) })
	product := 1
	for _, e := range entries[:3] {
		product *= e.id
	}
	return product
}

func main() {
	entries, err := readCounts("../input.txt")
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
	if len(entries) < 3 {
		fmt.Fprintln(os.Stderr, "need at least three distinct IDs")
		os.Exit(1)
	}

	fmt.Printf("Part 1: %d\n", productOfFirstThree(entries, func(a, b entry) bool { return a.count > b.count }))
	fmt.Printf("Part 2: %d\n", productOfFirstThree(entries, func(a, b entry) bool { return a.count < b.count }))
}
