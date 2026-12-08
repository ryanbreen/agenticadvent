use std::fs;

/// Shortest period `p` such that repeating a length-`p` pattern can match
/// every known (non-`?`) byte of `barcode`.
fn min_instructions(barcode: &[u8]) -> usize {
    (1..=barcode.len().max(1))
        .find(|&p| fits(barcode, p))
        .unwrap_or(1)
}

fn fits(barcode: &[u8], period: usize) -> bool {
    let mut slots = vec![b'?'; period];
    barcode.iter().enumerate().all(|(i, &c)| {
        if c == b'?' {
            return true;
        }
        let slot = &mut slots[i % period];
        if *slot == b'?' {
            *slot = c;
            true
        } else {
            *slot == c
        }
    })
}

fn main() {
    let input = fs::read_to_string("../input.txt").expect("failed to read ../input.txt");

    let part1: usize = input
        .lines()
        .map(str::trim)
        .filter(|l| !l.is_empty())
        .map(|l| min_instructions(l.as_bytes()))
        .sum();

    let joined: Vec<u8> = input.bytes().filter(|b| !b.is_ascii_whitespace()).collect();
    let part2 = min_instructions(&joined);

    println!("Part 1: {part1}");
    println!("Part 2: {part2}");
}
