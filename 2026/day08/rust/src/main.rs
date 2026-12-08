use std::fs;
use std::path::Path;

const PART2_OFFSET: u64 = 100_000_000_000_000;

struct Puzzle {
    seed: Vec<u8>,
    start: u64,
    length: u64,
}

fn parse(text: &str) -> Result<Puzzle, String> {
    let mut seed = None;
    let mut start = None;
    let mut length = None;
    for line in text.lines() {
        let Some((key, value)) = line.split_once(':') else {
            continue;
        };
        let value = value.trim();
        match key.trim() {
            "Seed" => seed = Some(value.as_bytes().to_vec()),
            "Password start" => start = value.parse().ok(),
            "Password length" => length = value.parse().ok(),
            _ => {}
        }
    }
    Ok(Puzzle {
        seed: seed.ok_or("missing seed")?,
        start: start.ok_or("missing password start")?,
        length: length.ok_or("missing password length")?,
    })
}

/// Length of the string after `n` steps.
fn len_after(seed_len: u64, n: u64) -> u64 {
    seed_len + n * (n + 1) / 2
}

/// Letter at 0-based position `pos` of the infinitely extended string.
///
/// Step `n` appends the reverse of the `n` letters starting at index `n - 1`,
/// so the letter at offset `k` of that block equals the letter at `2n - 2 - k`.
/// Each lookup therefore jumps to a far smaller position until it lands in the seed.
fn letter_at(seed: &[u8], mut pos: u64) -> u8 {
    let seed_len = seed.len() as u64;
    while pos >= seed_len {
        // Find the step n whose block contains pos: len_after(n-1) <= pos < len_after(n).
        let mut n = (((2 * (pos - seed_len)) as f64).sqrt()) as u64;
        while len_after(seed_len, n) <= pos {
            n += 1;
        }
        while n > 1 && len_after(seed_len, n - 1) > pos {
            n -= 1;
        }
        let offset = pos - len_after(seed_len, n - 1);
        pos = 2 * n - 2 - offset;
    }
    seed[pos as usize]
}

fn password(puzzle: &Puzzle, start: u64) -> String {
    (start..start + puzzle.length)
        .map(|i| letter_at(&puzzle.seed, i - 1) as char)
        .collect()
}

fn main() -> Result<(), String> {
    let path = Path::new("../input.txt");
    let text = fs::read_to_string(&path).map_err(|e| format!("{}: {e}", path.display()))?;
    let puzzle = parse(&text)?;

    println!("Part 1: {}", password(&puzzle, puzzle.start));
    println!("Part 2: {}", password(&puzzle, puzzle.start + PART2_OFFSET));
    Ok(())
}
