from math import isqrt
from pathlib import Path

lines = (Path(__file__).parent.parent / "input.txt").read_text().splitlines()
seed = lines[0].split(":")[1].strip()
start = int(lines[1].split(":")[1])
length = int(lines[2].split(":")[1])
SEED_LEN = len(seed)


def char_at(pos):
    """Letter at 0-indexed position pos of the infinitely extended string."""
    while pos >= SEED_LEN:
        # Smallest step n whose end length SEED_LEN + n(n+1)/2 exceeds pos.
        n = (isqrt(8 * (pos - SEED_LEN) + 1) - 1) // 2 + 1
        offset = pos - (SEED_LEN + n * (n - 1) // 2)
        # Step n copies indices n-1 .. 2n-2 reversed.
        pos = 2 * n - 2 - offset
    return seed[pos]


def password(first):
    return "".join(char_at(first - 1 + i) for i in range(length))


print(f"Part 1: {password(start)}")
print(f"Part 2: {password(start + 100000000000000)}")
