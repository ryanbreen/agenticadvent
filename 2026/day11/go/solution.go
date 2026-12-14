// Run: go run solution.go
package main

import (
	"bufio"
	"fmt"
	"math"
	"os"
	"slices"
	"strconv"
	"strings"
)

type instr struct {
	reflect bool // acc = x - acc, otherwise acc = acc + x
	x       int64
	cond    byte // 0 (none), '<' or '>'
	y       int64
}

type span struct{ lo, hi int64 } // inclusive

func parse(line string) (instr, error) {
	var in instr
	line, cond, hasCond := strings.Cut(line, " if acc ")
	if hasCond {
		op, num, _ := strings.Cut(cond, " ")
		y, err := strconv.ParseInt(num, 10, 64)
		if err != nil || (op != "<" && op != ">") {
			return in, fmt.Errorf("bad condition %q", cond)
		}
		in.cond, in.y = op[0], y
	}
	switch {
	case strings.HasPrefix(line, "acc = acc + "):
		line = strings.TrimPrefix(line, "acc = acc + ")
	case strings.HasSuffix(line, " - acc"):
		line = strings.TrimSuffix(strings.TrimPrefix(line, "acc = "), " - acc")
		in.reflect = true
	default:
		return in, fmt.Errorf("bad instruction %q", line)
	}
	x, err := strconv.ParseInt(line, 10, 64)
	in.x = x
	return in, err
}

func readInput() ([]instr, error) {
	f, err := os.Open("../input.txt")
	if err != nil {
		return nil, err
	}
	defer f.Close()

	var prog []instr
	sc := bufio.NewScanner(f)
	for sc.Scan() {
		line := strings.TrimSpace(sc.Text())
		if line == "" {
			continue
		}
		in, err := parse(line)
		if err != nil {
			return nil, err
		}
		prog = append(prog, in)
	}
	return prog, sc.Err()
}

func (in instr) holds(acc int64) bool {
	switch in.cond {
	case '<':
		return acc < in.y
	case '>':
		return acc > in.y
	}
	return true
}

func part1(prog []instr) int64 {
	acc := int64(2026)
	for _, in := range prog {
		if !in.holds(acc) {
			continue
		}
		if in.reflect {
			acc = in.x - acc
		} else {
			acc += in.x
		}
	}
	return acc
}

// clip restricts spans to the accumulator values where the condition holds
// (or fails, when negate is set).
func (in instr) clip(spans []span, negate bool) []span {
	lo, hi := int64(math.MinInt64), int64(math.MaxInt64)
	switch {
	case in.cond == 0:
		if negate {
			return nil
		}
	case (in.cond == '<') != negate:
		hi = in.y - 1
		if negate {
			hi = in.y // not (acc > y) means acc <= y
		}
	default:
		lo = in.y + 1
		if negate {
			lo = in.y // not (acc < y) means acc >= y
		}
	}
	var out []span
	for _, s := range spans {
		s.lo, s.hi = max(s.lo, lo), min(s.hi, hi)
		if s.lo <= s.hi {
			out = append(out, s)
		}
	}
	return out
}

func merge(spans []span) []span {
	slices.SortFunc(spans, func(a, b span) int {
		switch {
		case a.lo < b.lo:
			return -1
		case a.lo > b.lo:
			return 1
		}
		return 0
	})
	out := spans[:0]
	for _, s := range spans {
		if n := len(out); n > 0 && s.lo <= out[n-1].hi+1 {
			out[n-1].hi = max(out[n-1].hi, s.hi)
		} else {
			out = append(out, s)
		}
	}
	return out
}

// preimage returns the accumulator values that the instruction maps into target.
func (in instr) preimage(target []span) []span {
	moved := make([]span, len(target))
	for i, s := range target {
		if in.reflect {
			moved[i] = span{in.x - s.hi, in.x - s.lo}
		} else {
			moved[i] = span{s.lo - in.x, s.hi - in.x}
		}
	}
	// Either the instruction ran (condition held) or it was skipped and the
	// accumulator was already in the target.
	res := in.clip(moved, false)
	res = append(res, in.clip(slices.Clone(target), true)...)
	return merge(res)
}

func part2(prog []instr) int64 {
	spans := []span{{2026, 2026}}
	for _, in := range slices.Backward(prog) {
		spans = in.preimage(spans)
	}
	var total int64
	for _, s := range spans {
		total += s.hi - s.lo + 1
	}
	return total
}

func main() {
	prog, err := readInput()
	if err != nil {
		fmt.Fprintln(os.Stderr, "error:", err)
		os.Exit(1)
	}
	fmt.Println("Part 1:", part1(prog))
	fmt.Println("Part 2:", part2(prog))
}
