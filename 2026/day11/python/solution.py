import re
from collections import defaultdict
from pathlib import Path

TARGET = 2026
INF = 10**30

INSTRUCTION = re.compile(r"acc = (?:acc \+ (-?\d+)|(-?\d+) - acc)(?: if acc ([<>]) (-?\d+))?$")


def parse(text):
    """Yield (add, x, cmp, y): add=True means acc+x, else x-acc; cmp/y optional condition."""
    for line in text.splitlines():
        if not line.strip():
            continue
        m = INSTRUCTION.match(line.strip())
        plus, minus, cmp, y = m.groups()
        yield plus is not None, int(plus if plus is not None else minus), cmp, int(y) if y else None


def part1(program):
    acc = TARGET
    for add, x, cmp, y in program:
        if cmp == "<" and not acc < y or cmp == ">" and not acc > y:
            continue
        acc = acc + x if add else x - acc
    return acc


def part2(program):
    # Track how many inputs reach each accumulator value as a piecewise-constant
    # count: sorted (start, count) breakpoints, each holding until the next start.
    counts = [(-INF, 1), (INF, 0)]
    for add, x, cmp, y in program:
        segments = []
        for (lo, n), (nxt, _) in zip(counts, counts[1:]):
            hi = nxt - 1
            if cmp is None:
                parts = [(lo, hi, True)]
            elif cmp == "<":
                parts = [(lo, min(hi, y - 1), True), (max(lo, y), hi, False)]
            else:
                parts = [(max(lo, y + 1), hi, True), (lo, min(hi, y), False)]
            for plo, phi, applies in parts:
                if plo > phi:
                    continue
                if not applies:
                    segments.append((plo, phi, n))
                elif add:
                    segments.append((plo + x, phi + x, n))
                else:
                    segments.append((x - phi, x - plo, n))
        deltas = defaultdict(int)
        for lo, hi, n in segments:
            deltas[lo] += n
            deltas[hi + 1] -= n
        counts, running = [], 0
        for point in sorted(deltas):
            running += deltas[point]
            if not counts or counts[-1][1] != running:
                counts.append((point, running))
    return next(n for (lo, n), (nxt, _) in zip(counts, counts[1:]) if lo <= TARGET < nxt)


if __name__ == "__main__":
    program = list(parse((Path(__file__).parent.parent / "input.txt").read_text()))
    print(f"Part 1: {part1(program)}")
    print(f"Part 2: {part2(program)}")
