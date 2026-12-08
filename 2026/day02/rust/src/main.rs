use std::fs;
use std::process;

const COLORS: usize = 6;

fn color_index(c: char) -> Result<usize, String> {
    "roygbv"
        .find(c)
        .ok_or_else(|| format!("invalid waypoint color: {c:?}"))
}

/// Distance from `from` to the next waypoint of color `to` (a full lap if equal).
fn distance(from: usize, to: usize) -> usize {
    (to + COLORS - from - 1) % COLORS + 1
}

fn part1(program: &[usize]) -> usize {
    let mut pos = 0;
    let mut total = 0;
    for &next in program {
        total += distance(pos, next);
        pos = next;
    }
    total
}

/// Greedy: always take the farthest available color.
fn part2(program: &[usize]) -> usize {
    let mut counts = [0usize; COLORS];
    for &c in program {
        counts[c] += 1;
    }
    let mut pos = 0;
    let mut total = 0;
    for _ in program {
        let (best, dist) = (0..COLORS)
            .filter(|&c| counts[c] > 0)
            .map(|c| (c, distance(pos, c)))
            .max_by_key(|&(_, d)| d)
            .expect("program has remaining instructions");
        counts[best] -= 1;
        total += dist;
        pos = best;
    }
    total
}

fn run() -> Result<(), String> {
    let text = fs::read_to_string("../input.txt").map_err(|e| format!("reading input: {e}"))?;
    let program = text
        .trim()
        .chars()
        .map(color_index)
        .collect::<Result<Vec<_>, _>>()?;
    println!("Part 1: {}", part1(&program));
    println!("Part 2: {}", part2(&program));
    Ok(())
}

fn main() {
    if let Err(e) = run() {
        eprintln!("{e}");
        process::exit(1);
    }
}
