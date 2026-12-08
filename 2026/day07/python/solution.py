import re
from pathlib import Path

import numpy as np

LINES = (Path(__file__).parent.parent / "input.txt").read_text().splitlines()

AT = re.compile(r"(\w+) is at (-?\d+),(-?\d+)")
OFFSET = re.compile(r"(\w+) is ([+-]\d+),([+-]\d+) from (\w+)")
BETWEEN = re.compile(r"(\w+) is between (\w+) and (\w+)")


def parse(lines):
    """Turn each instruction into a linear equation: ({name: coefficient}, (x, y))."""
    equations = []
    for line in lines:
        if m := AT.fullmatch(line):
            equations.append(({m[1]: 1}, (int(m[2]), int(m[3]))))
        elif m := OFFSET.fullmatch(line):
            equations.append(({m[1]: 1, m[4]: -1}, (int(m[2]), int(m[3]))))
        elif m := BETWEEN.fullmatch(line):
            equations.append(({m[1]: 2, m[2]: -1, m[3]: -1}, (0, 0)))
    return equations


def solve(equations):
    names = sorted({name for coefs, _ in equations for name in coefs})
    column = {name: i for i, name in enumerate(names)}
    matrix = np.zeros((len(equations), len(names)))
    values = np.array([rhs for _, rhs in equations], dtype=float)
    for row, (coefs, _) in enumerate(equations):
        for name, coef in coefs.items():
            matrix[row, column[name]] = coef
    solution = np.linalg.lstsq(matrix, values, rcond=None)[0]
    return {name: solution[column[name]] for name in names}


def fmt(point):
    return f"{round(point[0])},{round(point[1])}"


locations = solve(parse(LINES))
print(f"Part 1: {fmt(locations['SHOVEL'])}")
print(f"Part 2: {fmt(locations['X'])}")
