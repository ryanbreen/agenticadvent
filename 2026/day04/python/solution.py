from pathlib import Path


def min_instructions(barcode: str) -> int:
    """Smallest period whose residue classes each hold at most one known color."""
    n = len(barcode)
    for period in range(1, n):
        if all(len(set(barcode[r::period]) - {"?"}) <= 1 for r in range(period)):
            return period
    return max(n, 1)


def main() -> None:
    text = (Path(__file__).parent.parent / "input.txt").read_text()
    barcodes = text.split()
    print(f"Part 1: {sum(map(min_instructions, barcodes))}")
    print(f"Part 2: {min_instructions(''.join(barcodes))}")


if __name__ == "__main__":
    main()
