import re
import sys
from collections import deque
from functools import cache
from heapq import heappop, heappush
from pathlib import Path

N, S, W, E = range(4)
STEP = {N: (-1, 0), S: (1, 0), W: (0, -1), E: (0, 1)}
OPPOSITE = {N: S, S: N, W: E, E: W}
EXPANSIONS = 8

input_path = Path(sys.argv[1]) if len(sys.argv) > 1 else Path(__file__).parent.parent / "input.txt"
ROOMS = {
    name: (recursive.split(), mundane.split())
    for name, recursive, mundane in re.findall(
        r'Room "(.)":\n\n((?:.+\n)+)\n((?:.+\n?)+)', input_path.read_text()
    )
}
SIZE = len(next(iter(ROOMS.values()))[0])
MID = SIZE // 2
DOORS = {N: (0, MID), S: (SIZE - 1, MID), W: (MID, 0), E: (MID, SIZE - 1)}


def inside(r, c):
    return 0 <= r < SIZE and 0 <= c < SIZE


@cache
def room(name):
    """Door-to-door distances inside one mundane room, keyed by (side, 0)."""
    grid = ROOMS[name][1]
    table = {}
    for side, start in DOORS.items():
        seen = {start: 0}
        queue = deque([start])
        while queue:
            r, c = queue.popleft()
            for dr, dc in STEP.values():
                nr, nc = r + dr, c + dc
                if inside(nr, nc) and grid[nr][nc] == "." and (nr, nc) not in seen:
                    seen[nr, nc] = seen[r, c] + 1
                    queue.append((nr, nc))
        row = {(o, 0): seen[d] for o, d in DOORS.items() if o != side and d in seen}
        if row:
            table[side, 0] = row
    return table


def on_border(r, c, side):
    """True when a child at (r, c) touches the parent's border on this side."""
    return (r, c)[side // 2] == (SIZE - 1 if side % 2 else 0)


def solve_children(tables, sources):
    """Dijkstra over child ports from a set of start nodes; yields distances."""
    dist = dict.fromkeys(sources, 0)
    heap = [(0, s) for s in sources]
    while heap:
        d, node = heappop(heap)
        if d > dist[node]:
            continue
        r, c, port = node
        edges = [((r, c, o), w) for o, w in tables[r][c][port].items()]
        side, i = port
        nr, nc = r + STEP[side][0], c + STEP[side][1]
        if inside(nr, nc) and (OPPOSITE[side], i) in tables[nr][nc]:
            edges.append(((nr, nc, (OPPOSITE[side], i)), 1))
        for nxt, w in edges:
            if d + w < dist.get(nxt, 1 << 62):
                dist[nxt] = d + w
                heappush(heap, (d + w, nxt))
    return dist


def child_tables(name, level):
    return [[block(ch, level - 1) for ch in row] for row in ROOMS[name][0]]


@cache
def block(name, level):
    """Distances between border doors of a block, using only paths inside it."""
    if level == 0:
        return room(name)
    width = SIZE ** (level - 1)
    tables = child_tables(name, level)
    parent_port = {
        (r, c, (side, i)): (side, (c if side < 2 else r) * width + i)
        for r in range(SIZE)
        for c in range(SIZE)
        for side, i in tables[r][c]
        if on_border(r, c, side)
    }
    result = {}
    for start, port in parent_port.items():
        dist = solve_children(tables, [start])
        row = {parent_port[n]: d for n, d in dist.items() if n in parent_port and d}
        if row:
            result[port] = row
    return result


def part1():
    tables = child_tables("T", EXPANSIONS + 1)
    starts = [
        (r, 0, (W, i)) for r in range(SIZE) for (side, i) in tables[r][0] if side == W
    ]
    dist = solve_children(tables, starts)
    return min(d for (r, c, (side, i)), d in dist.items() if c == SIZE - 1 and side == E)


def part2():
    return 0


if __name__ == "__main__":
    print(f"Part 1: {part1()}")
    print(f"Part 2: {part2()}")
