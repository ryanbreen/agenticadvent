from collections import Counter
from math import prod
from pathlib import Path

ids = (Path(__file__).parent.parent / "input.txt").read_text().split()
counts = Counter(map(int, ids)).most_common()

print(f"Part 1: {prod(i for i, _ in counts[:3])}")
print(f"Part 2: {prod(i for i, _ in counts[-3:])}")
