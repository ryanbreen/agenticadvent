use std::collections::HashMap;
use std::fs;
use std::process;

const EPS: f64 = 1e-9;

enum Rule<'a> {
    At(f64, f64),
    Offset(&'a str, f64, f64),
    Between(&'a str, &'a str),
}

fn parse_point(s: &str) -> Option<(f64, f64)> {
    let (x, y) = s.split_once(',')?;
    Some((x.parse().ok()?, y.parse().ok()?))
}

fn parse_line(line: &str) -> Option<(&str, Rule<'_>)> {
    let words: Vec<&str> = line.split_whitespace().collect();
    let rule = match words.as_slice() {
        [name, "is", "at", p] => {
            let (x, y) = parse_point(p)?;
            (*name, Rule::At(x, y))
        }
        [name, "is", d, "from", base] => {
            let (dx, dy) = parse_point(d)?;
            (*name, Rule::Offset(base, dx, dy))
        }
        [name, "is", "between", a, "and", b] => (*name, Rule::Between(a, b)),
        _ => return None,
    };
    Some(rule)
}

/// Solve the instructions as a linear system (one unknown per location,
/// columns `n` and `n + 1` hold the x and y right-hand sides) by
/// Gauss-Jordan elimination. Returns the locations that are fully determined.
fn solve<'a>(rules: &[(&'a str, Rule<'a>)]) -> HashMap<&'a str, (i64, i64)> {
    let mut ids: HashMap<&str, usize> = HashMap::new();
    for (name, rule) in rules {
        let refs: [Option<&str>; 3] = match rule {
            Rule::At(..) => [Some(name), None, None],
            Rule::Offset(base, ..) => [Some(name), Some(base), None],
            Rule::Between(a, b) => [Some(name), Some(a), Some(b)],
        };
        for r in refs.into_iter().flatten() {
            let next = ids.len();
            ids.entry(r).or_insert(next);
        }
    }
    let n = ids.len();
    let width = n + 2;

    let mut rows: Vec<Vec<f64>> = rules
        .iter()
        .map(|(name, rule)| {
            let mut row = vec![0.0; width];
            row[ids[name]] += 1.0;
            match *rule {
                Rule::At(x, y) => (row[n], row[n + 1]) = (x, y),
                Rule::Offset(base, dx, dy) => {
                    row[ids[base]] -= 1.0;
                    (row[n], row[n + 1]) = (dx, dy);
                }
                Rule::Between(a, b) => {
                    row[ids[name]] += 1.0;
                    row[ids[a]] -= 1.0;
                    row[ids[b]] -= 1.0;
                }
            }
            row
        })
        .collect();

    let mut pivot_of = vec![usize::MAX; n];
    let mut next_row = 0;
    for col in 0..n {
        let Some(best) = (next_row..rows.len())
            .max_by(|&a, &b| rows[a][col].abs().total_cmp(&rows[b][col].abs()))
            .filter(|&r| rows[r][col].abs() > EPS)
        else {
            continue;
        };
        rows.swap(next_row, best);
        let pivot_row = std::mem::take(&mut rows[next_row]);
        let scale = pivot_row[col];
        let pivot_row: Vec<f64> = pivot_row.iter().map(|v| v / scale).collect();
        for row in rows.iter_mut().filter(|r| !r.is_empty()) {
            let factor = row[col];
            if factor.abs() > EPS {
                for (v, p) in row.iter_mut().zip(&pivot_row) {
                    *v -= factor * p;
                }
            }
        }
        rows[next_row] = pivot_row;
        pivot_of[col] = next_row;
        next_row += 1;
    }

    ids.into_iter()
        .filter_map(|(name, col)| {
            let row = &rows[*pivot_of.get(col).filter(|&&r| r != usize::MAX)?];
            let determined = (0..n).all(|c| c == col || row[c].abs() < EPS);
            determined.then(|| (name, (row[n].round() as i64, row[n + 1].round() as i64)))
        })
        .collect()
}

fn describe(known: &HashMap<&str, (i64, i64)>, name: &str) -> String {
    known
        .get(name)
        .map_or_else(|| "unknown".to_string(), |(x, y)| format!("{x},{y}"))
}

fn main() {
    let input = fs::read_to_string("../input.txt").unwrap_or_else(|e| {
        eprintln!("cannot read ../input.txt: {e}");
        process::exit(1);
    });
    let rules: Vec<_> = input.lines().filter_map(parse_line).collect();
    let known = solve(&rules);
    println!("Part 1: {}", describe(&known, "SHOVEL"));
    println!("Part 2: {}", describe(&known, "X"));
}
