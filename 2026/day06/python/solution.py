from collections import defaultdict, deque
from itertools import product
from math import isqrt
from pathlib import Path

ANCHORS = {1: (47, 30), 2: (29, 59), 3: (56, 35)}
TARGET = 2026


def parse(text):
    graph = defaultdict(set)
    for line in text.splitlines():
        node, _, rest = line.partition("-")
        for other in rest.split(","):
            graph[int(node)].add(int(other))
            graph[int(other)].add(int(node))
    return graph


def distances(graph, start):
    dist = {start: 0}
    queue = deque([start])
    while queue:
        node = queue.popleft()
        for nxt in graph[node]:
            if nxt not in dist:
                dist[nxt] = dist[node] + 1
                queue.append(nxt)
    return dist


def layout(graph):
    """Place every light on 0..n-1 grid coordinates, up to rotation/reflection."""
    n = isqrt(len(graph))
    corners = [node for node, links in graph.items() if len(links) == 2]
    origin = corners[0]
    from_origin = distances(graph, origin)
    adjacent = next(c for c in corners if from_origin[c] == n - 1)
    from_adjacent = distances(graph, adjacent)
    return n, {
        node: (
            (from_origin[node] - from_adjacent[node] + n - 1) // 2,
            (from_origin[node] + from_adjacent[node] - n + 1) // 2,
        )
        for node in graph
    }


def part1(n, coords):
    middle = (n // 2, n // 2)
    return next(node for node, pos in coords.items() if pos == middle)


def part2(n, coords):
    last = n - 1
    for swap, flip_x, flip_y in product((False, True), repeat=3):

        def orient(pos):
            x, y = pos[::-1] if swap else pos
            return (last - x if flip_x else x, last - y if flip_y else y)

        ox, oy = orient(coords[1])
        dx, dy = ANCHORS[1][0] - ox, ANCHORS[1][1] - oy

        def place(node):
            x, y = orient(coords[node])
            return x + dx, y + dy

        if all(place(node) == ANCHORS[node] for node in ANCHORS):
            x, y = place(TARGET)
            return f"{x},{y}"
    raise ValueError("no orientation matches the anchor lights")


def main():
    text = (Path(__file__).parent.parent / "input.txt").read_text().strip()
    n, coords = layout(parse(text))
    print(f"Part 1: {part1(n, coords)}")
    print(f"Part 2: {part2(n, coords)}")


if __name__ == "__main__":
    main()
