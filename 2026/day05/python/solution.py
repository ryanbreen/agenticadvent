import re
from pathlib import Path

input_text = (Path(__file__).parent.parent / "input.txt").read_text().strip()

MAX_VALUE = 9999


def make_button(label):
    """Turn a button label into a function from displayed value to new value."""
    if label == "oct":
        return lambda v: int(f"{v:o}")
    if label == "bksp":
        return lambda v: v // 10
    if label.startswith("*"):
        factor = int(label[1:])
        return lambda v: v * factor
    if label.startswith("/"):
        divisor = int(label[1:])
        return lambda v: v // divisor
    if "->" in label:
        old, new = label.split("->")
        return lambda v: int(str(v).replace(old, new))
    return lambda v: int(str(v) + label) if v else int(label)


buttons = [make_button(label) for label in re.findall(r"\[([^\]]+)\]", input_text)]


def part1():
    seen = frontier = {0}
    for _ in range(3):
        frontier = {press(v) for v in frontier for press in buttons}
        seen = seen | frontier
    return sum(seen)


def part2():
    seen = {0}
    stack = [0]
    while stack:
        value = stack.pop()
        for press in buttons:
            new = press(value)
            if new <= MAX_VALUE and new not in seen:
                seen.add(new)
                stack.append(new)
    return sum(seen)


print(f"Part 1: {part1()}")
print(f"Part 2: {part2()}")
