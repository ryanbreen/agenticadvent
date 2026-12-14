from math import prod
from pathlib import Path

import numpy as np

input_text = (Path(__file__).parent.parent / "input.txt").read_text().strip()

DIRECTIONS = [(-1, 0), (1, 0), (0, -1), (0, 1)]
UNREACHABLE = 1 << 20


class Robot:
    """One robot's maze component: moves between its cells, stay-put on walls."""

    def __init__(self, grid, start):
        index = {start: 0}
        cells = [start]
        for r, c in cells:  # the list grows while we walk it
            for dr, dc in DIRECTIONS:
                q = (r + dr, c + dc)
                if grid[q[0]][q[1]] != "#" and q not in index:
                    index[q] = len(cells)
                    cells.append(q)
        self.size = len(cells)
        self.moves = np.array(
            [[index.get((r + dr, c + dc), i) for i, (r, c) in enumerate(cells)] for dr, dc in DIRECTIONS]
        )
        shelter = next(i for i, (r, c) in enumerate(cells) if grid[r][c] == "S")
        self.dist = self.distances_to(shelter)

    def distances_to(self, goal):
        dist = np.full(self.size, UNREACHABLE)
        dist[goal] = 0
        while True:
            better = np.minimum(dist, 1 + dist[self.moves].min(axis=0))
            if (better == dist).all():
                return dist
            dist = better


def parse_robots(block):
    grid = block.split("\n")
    # Every maze component holds exactly one robot and one shelter, so robots
    # never interact; only the shared instruction stream couples them.
    return [Robot(grid, (r, c)) for r, row in enumerate(grid) for c, ch in enumerate(row) if ch == "@"]


def padded(arrays, fill):
    width = max(a.shape[-1] for a in arrays)
    return np.stack([np.pad(a, [(0, 0)] * (a.ndim - 1) + [(0, width - a.shape[-1])], constant_values=fill) for a in arrays])


def broadcast_cost(robots):
    """Fewest shared instructions that put every robot on its shelter (pruned BFS)."""
    count = len(robots)
    moves = padded([r.moves for r in robots], 0)  # (robot, direction, cell)
    dist = padded([r.dist for r in robots], UNREACHABLE)  # (robot, cell)
    lanes = np.arange(count)
    shifts = np.cumsum([0] + [(r.size - 1).bit_length() for r in robots[:-1]])

    def remaining(states):
        return dist[lanes, states].max(axis=1)

    def encode(states):
        return (states.astype(np.int64) << shifts).sum(axis=1)

    start = np.zeros((1, count), dtype=np.int64)
    budget = int(remaining(start)[0])
    while True:
        # Any budget >= the optimum finds the optimum, so grow it geometrically.
        frontier, seen = start, encode(start)
        for steps in range(budget + 1):
            if (remaining(frontier) == 0).any():
                return steps
            spare = budget - steps - 1
            successors = np.concatenate([moves[lanes, d, frontier] for d in range(4)])
            successors = successors[remaining(successors) <= spare]
            codes, first = np.unique(encode(successors), return_index=True)
            slot = np.searchsorted(seen, codes)
            known = seen[np.minimum(slot, len(seen) - 1)] == codes
            frontier = successors[first[~known]]
            seen = np.insert(seen, slot[~known], codes[~known])
            if not len(frontier):
                break
        budget += max(1, budget // 10)


regions = [parse_robots(block) for block in input_text.split("\n\n")]


def part1():
    return prod(sum(r.dist[0] for r in robots) for robots in regions)


def part2():
    return prod(broadcast_cost(robots) for robots in regions)


if __name__ == "__main__":
    print(f"Part 1: {part1()}")
    print(f"Part 2: {part2()}")
