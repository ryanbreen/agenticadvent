use std::collections::HashMap;
use std::fs;
use std::process;

fn parse(input: &str) -> Result<Vec<u64>, std::num::ParseIntError> {
    input
        .lines()
        .map(str::trim)
        .filter(|line| !line.is_empty())
        .map(str::parse)
        .collect()
}

/// Returns `(id, count)` pairs sorted by ascending count, then ascending id.
fn ranked_counts(ids: &[u64]) -> Vec<(u64, usize)> {
    let mut counts: HashMap<u64, usize> = HashMap::new();
    for &id in ids {
        *counts.entry(id).or_default() += 1;
    }
    let mut ranked: Vec<_> = counts.into_iter().collect();
    ranked.sort_unstable_by_key(|&(id, count)| (count, id));
    ranked
}

fn part1(ranked: &[(u64, usize)]) -> u64 {
    ranked.iter().rev().take(3).map(|&(id, _)| id).product()
}

fn part2(ranked: &[(u64, usize)]) -> u64 {
    ranked.iter().take(3).map(|&(id, _)| id).product()
}

fn main() {
    let input = fs::read_to_string("../input.txt").unwrap_or_else(|e| {
        eprintln!("cannot read ../input.txt: {e}");
        process::exit(1);
    });
    let ids = parse(&input).unwrap_or_else(|e| {
        eprintln!("invalid input: {e}");
        process::exit(1);
    });
    let ranked = ranked_counts(&ids);
    println!("Part 1: {}", part1(&ranked));
    println!("Part 2: {}", part2(&ranked));
}
