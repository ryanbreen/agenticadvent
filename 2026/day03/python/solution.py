from pathlib import Path

text = (Path(__file__).parent.parent / "input.txt").read_text()
trees = {
    (x, y)
    for y, row in enumerate(text.split())
    for x, ch in enumerate(row)
    if ch == "#"
}


def count_squares(*, rotated):
    """Count squares once each, keyed by the edge vector (dx, dy) with dx > 0, dy >= 0."""
    total = 0
    for x, y in trees:
        # Only scan edges reaching right of / below the tree; each square has one such edge from each corner.
        for x2, y2 in trees:
            dx, dy = x2 - x, y2 - y
            if dx <= 0 or dy < 0 or (dy and not rotated):
                continue
            if (x - dy, y + dx) in trees and (x2 - dy, y2 + dx) in trees:
                total += 1
    return total


if __name__ == "__main__":
    print(f"Part 1: {count_squares(rotated=False)}")
    print(f"Part 2: {count_squares(rotated=True)}")
