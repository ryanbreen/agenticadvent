use std::fs;
use std::ops::RangeInclusive;
use std::str::FromStr;

const ITEM: i64 = 2026;
const LOW: i64 = i64::MIN / 4;
const HIGH: i64 = i64::MAX / 4;

#[derive(Clone, Copy)]
enum Op {
    Add(i64),
    SubFrom(i64),
}

#[derive(Clone, Copy)]
enum Cond {
    Always,
    Less(i64),
    Greater(i64),
}

struct Instruction {
    op: Op,
    cond: Cond,
}

impl Op {
    fn apply(self, acc: i64) -> i64 {
        match self {
            Op::Add(x) => acc + x,
            Op::SubFrom(x) => x - acc,
        }
    }
}

impl Cond {
    fn holds(self, acc: i64) -> bool {
        match self {
            Cond::Always => true,
            Cond::Less(y) => acc < y,
            Cond::Greater(y) => acc > y,
        }
    }

    /// Accumulator values for which the condition holds, and those for which it fails.
    fn regions(self) -> (RangeInclusive<i64>, RangeInclusive<i64>) {
        match self {
            Cond::Always => (LOW..=HIGH, 1..=0),
            Cond::Less(y) => (LOW..=y - 1, y..=HIGH),
            Cond::Greater(y) => (y + 1..=HIGH, LOW..=y),
        }
    }
}

impl FromStr for Instruction {
    type Err = String;

    fn from_str(line: &str) -> Result<Self, String> {
        let bad = || format!("bad instruction: {line}");
        let num = |s: &str| s.parse::<i64>().map_err(|_| bad());
        let t: Vec<&str> = line.split_whitespace().collect();
        let op = match t.as_slice() {
            ["acc", "=", "acc", "+", x, ..] => Op::Add(num(x)?),
            ["acc", "=", x, "-", "acc", ..] => Op::SubFrom(num(x)?),
            _ => return Err(bad()),
        };
        let cond = match t.iter().position(|&s| s == "if") {
            None => Cond::Always,
            Some(i) => match t[i + 1..] {
                ["acc", "<", y] => Cond::Less(num(y)?),
                ["acc", ">", y] => Cond::Greater(num(y)?),
                _ => return Err(bad()),
            },
        };
        Ok(Instruction { op, cond })
    }
}

fn run(program: &[Instruction], mut acc: i64) -> i64 {
    for ins in program {
        if ins.cond.holds(acc) {
            acc = ins.op.apply(acc);
        }
    }
    acc
}

/// Sorts and merges overlapping or adjacent intervals.
fn normalize(mut set: Vec<(i64, i64)>) -> Vec<(i64, i64)> {
    set.sort_unstable();
    let mut out: Vec<(i64, i64)> = Vec::with_capacity(set.len());
    for (lo, hi) in set {
        match out.last_mut() {
            Some(last) if lo <= last.1 + 1 => last.1 = last.1.max(hi),
            _ => out.push((lo, hi)),
        }
    }
    out
}

/// All accumulator values that the instruction maps into `set`.
fn preimage(ins: &Instruction, set: &[(i64, i64)]) -> Vec<(i64, i64)> {
    let (taken, skipped) = ins.cond.regions();
    let mut out = Vec::with_capacity(set.len() * 2);
    for &(lo, hi) in set {
        let (a, b) = match ins.op {
            Op::Add(x) => (lo - x, hi - x),
            Op::SubFrom(x) => (x - hi, x - lo),
        };
        let (a, b) = (a.max(*taken.start()), b.min(*taken.end()));
        if a <= b {
            out.push((a, b));
        }
        let (a, b) = (lo.max(*skipped.start()), hi.min(*skipped.end()));
        if a <= b {
            out.push((a, b));
        }
    }
    normalize(out)
}

fn count_inputs(program: &[Instruction]) -> i64 {
    let set = program
        .iter()
        .rev()
        .fold(vec![(ITEM, ITEM)], |set, ins| preimage(ins, &set));
    set.iter().map(|(lo, hi)| hi - lo + 1).sum()
}

fn main() {
    let text = fs::read_to_string("../input.txt").expect("cannot read ../input.txt");
    let program: Vec<Instruction> = text
        .lines()
        .filter(|l| !l.trim().is_empty())
        .map(|l| l.parse().unwrap_or_else(|e| panic!("{e}")))
        .collect();
    println!("Part 1: {}", run(&program, ITEM));
    println!("Part 2: {}", count_inputs(&program));
}
