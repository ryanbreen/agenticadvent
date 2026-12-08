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

func (p point) add(q point) point { return point{p.x + q.x, p.y + q.y} }
func (p point) sub(q point) point { return point{p.x - q.x, p.y - q.y} }
func (p point) scale(k int) point { return point{p.x * k, p.y * k} }
func (p point) half() point       { return point{p.x / 2, p.y / 2} }

// between records mid == (a + b) / 2, by location index.
type between struct{ mid, a, b int }

// world tracks locations in a weighted union-find: every location is stored
// relative to its class root, so offsets between locations of one class are
// known even when no absolute position is. Index 0 is the origin (0,0).
type world struct {
	ids      map[string]int
	parent   []int
	off      []point // position of i minus position of parent[i]
	betweens []between
}

func newWorld() *world {
	w := &world{ids: map[string]int{}}
	w.id("") // origin
	return w
}

func (w *world) id(name string) int {
	if i, ok := w.ids[name]; ok {
		return i
	}
	i := len(w.parent)
	w.ids[name] = i
	w.parent = append(w.parent, i)
	w.off = append(w.off, point{})
	return i
}

// find returns the class root of i and the position of i minus that root.
func (w *world) find(i int) (int, point) {
	if w.parent[i] == i {
		return i, point{}
	}
	root, o := w.find(w.parent[i])
	w.parent[i] = root
	w.off[i] = w.off[i].add(o)
	return root, w.off[i]
}

// rel returns pos(y) - pos(x) when x and y are in the same class.
func (w *world) rel(x, y int) (point, bool) {
	rx, ox := w.find(x)
	ry, oy := w.find(y)
	return oy.sub(ox), rx == ry
}

// join asserts pos(y) - pos(x) == d and reports whether it was new.
func (w *world) join(x, y int, d point) bool {
	rx, ox := w.find(x)
	ry, oy := w.find(y)
	if rx == ry {
		return false
	}
	w.parent[ry] = rx
	w.off[ry] = ox.add(d).sub(oy)
	return true
}

func parsePair(s string) (point, error) {
	xs, ys, ok := strings.Cut(s, ",")
	if !ok {
		return point{}, fmt.Errorf("bad pair %q", s)
	}
	x, err := strconv.Atoi(xs)
	if err != nil {
		return point{}, err
	}
	y, err := strconv.Atoi(ys)
	if err != nil {
		return point{}, err
	}
	return point{x, y}, nil
}

func readWorld(path string) (*world, error) {
	f, err := os.Open(path)
	if err != nil {
		return nil, err
	}
	defer f.Close()

	w := newWorld()
	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		fields := strings.Fields(scanner.Text())
		if len(fields) < 4 {
			continue
		}
		name := w.id(fields[0])
		switch {
		case fields[2] == "at":
			p, err := parsePair(fields[3])
			if err != nil {
				return nil, err
			}
			w.join(0, name, p)
		case fields[2] == "between" && len(fields) == 6:
			w.betweens = append(w.betweens, between{name, w.id(fields[3]), w.id(fields[5])})
		case fields[3] == "from" && len(fields) == 5:
			d, err := parsePair(fields[2])
			if err != nil {
				return nil, err
			}
			w.join(w.id(fields[4]), name, d)
		}
	}
	return w, scanner.Err()
}

// infer applies the midpoint relations until nothing new is learned.
// A midpoint says 2*mid = a + b; whenever two of mid, a and b are related to
// each other the third follows, and two midpoints sharing relations
// constrain each other the same way.
func (w *world) infer() {
	for changed := true; changed; {
		changed = false
		for _, m := range w.betweens {
			if d, ok := w.rel(m.a, m.b); ok {
				// mid = a + d/2
				changed = w.join(m.a, m.mid, d.half()) || changed
			}
			if d, ok := w.rel(m.mid, m.a); ok {
				// b = mid + (mid - a)
				changed = w.join(m.mid, m.b, d.scale(-1)) || changed
			}
			if d, ok := w.rel(m.mid, m.b); ok {
				changed = w.join(m.mid, m.a, d.scale(-1)) || changed
			}
		}
		for i, m1 := range w.betweens {
			for _, m2 := range w.betweens[i+1:] {
				for _, m2ends := range [][2]int{{m2.a, m2.b}, {m2.b, m2.a}} {
					changed = w.pair(m1, m2.mid, m2ends[0], m2ends[1]) || changed
				}
			}
		}
	}
}

// pair relates two midpoints: with dm = mid2-mid1, da = a2-a1, db = b2-b1 we
// have 2*dm = da + db, so any two known offsets give the third.
func (w *world) pair(m1 between, mid2, a2, b2 int) bool {
	dm, okM := w.rel(m1.mid, mid2)
	da, okA := w.rel(m1.a, a2)
	db, okB := w.rel(m1.b, b2)
	switch {
	case okA && okB && !okM:
		return w.join(m1.mid, mid2, da.add(db).half())
	case okM && okA && !okB:
		return w.join(m1.b, b2, dm.scale(2).sub(da))
	case okM && okB && !okA:
		return w.join(m1.a, a2, dm.scale(2).sub(db))
	}
	return false
}

func (w *world) locate(name string) (point, bool) {
	i, ok := w.ids[name]
	if !ok {
		return point{}, false
	}
	return w.rel(0, i)
}

func main() {
	w, err := readWorld("../input.txt")
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
	w.infer()
	for _, part := range []struct{ label, name string }{{"Part 1", "SHOVEL"}, {"Part 2", "X"}} {
		if p, ok := w.locate(part.name); ok {
			fmt.Printf("%s: %d,%d\n", part.label, p.x, p.y)
		} else {
			fmt.Printf("%s: unresolved\n", part.label)
		}
	}
}
