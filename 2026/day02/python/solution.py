from collections import Counter
from pathlib import Path

COLORS = "roygbv"
INDEX = {color: i for i, color in enumerate(COLORS)}

program = (Path(__file__).parent.parent / "input.txt").read_text().strip()


def distance(pos, target):
    """Steps from pos to the next waypoint of color target (a full lap if already there)."""
    return (target - pos) % 6 or 6


def part1():
    pos = 0
    total = 0
    for char in program:
        target = INDEX[char]
        total += distance(pos, target)
        pos = target
    return total


def part2():
    remaining = Counter(INDEX[char] for char in program)
    pos = 0
    total = 0
    for _ in range(len(program)):
        # Prefer the furthest reachable color: 6 steps, then 5, ... down to 1.
        for step in range(6, 0, -1):
            target = (pos + step) % 6
            if remaining[target]:
                remaining[target] -= 1
                total += step
                pos = target
                break
    return total


print(f"Part 1: {part1()}")
print(f"Part 2: {part2()}")
