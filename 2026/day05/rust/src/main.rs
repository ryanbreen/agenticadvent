use std::collections::HashSet;
use std::fs;
use std::str::FromStr;

const DISPLAY_LIMIT: u64 = 10_000;

#[derive(Debug, Clone)]
enum Button {
    Append(String),
    Mul(u64),
    Div(u64),
    Replace(String, String),
    Oct,
    Backspace,
}

impl FromStr for Button {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let inner = s
            .strip_prefix('[')
            .and_then(|s| s.strip_suffix(']'))
            .ok_or_else(|| format!("bad button: {s}"))?;
        let num = |t: &str| t.parse::<u64>().map_err(|e| format!("{s}: {e}"));
        Ok(match inner {
            "oct" => Button::Oct,
            "bksp" => Button::Backspace,
            _ if inner.starts_with('*') => Button::Mul(num(&inner[1..])?),
            _ if inner.starts_with('/') => Button::Div(num(&inner[1..])?),
            _ => match inner.split_once("->") {
                Some((a, b)) => Button::Replace(a.to_string(), b.to_string()),
                None => Button::Append(inner.to_string()),
            },
        })
    }
}

impl Button {
    fn press(&self, value: u64) -> Option<u64> {
        match self {
            Button::Append(a) if value == 0 => a.parse().ok(),
            Button::Append(a) => format!("{value}{a}").parse().ok(),
            Button::Mul(a) => value.checked_mul(*a),
            Button::Div(a) => value.checked_div(*a),
            Button::Replace(a, b) => value.to_string().replace(a.as_str(), b).parse().ok(),
            Button::Oct => format!("{value:o}").parse().ok(),
            Button::Backspace => Some(value / 10),
        }
    }
}

fn reachable(buttons: &[Button], max_presses: Option<usize>, limit: Option<u64>) -> u64 {
    let mut seen = HashSet::from([0u64]);
    let mut frontier = vec![0u64];
    let mut presses = 0;
    while !frontier.is_empty() && max_presses.map_or(true, |m| presses < m) {
        let mut next = Vec::new();
        for &v in &frontier {
            for next_value in buttons.iter().filter_map(|b| b.press(v)) {
                if limit.map_or(true, |l| next_value < l) && seen.insert(next_value) {
                    next.push(next_value);
                }
            }
        }
        frontier = next;
        presses += 1;
    }
    seen.iter().sum()
}

fn main() -> Result<(), String> {
    let input = fs::read_to_string("../input.txt").map_err(|e| e.to_string())?;
    let buttons = input
        .split_whitespace()
        .map(str::parse)
        .collect::<Result<Vec<Button>, _>>()?;

    println!("Part 1: {}", reachable(&buttons, Some(3), None));
    println!("Part 2: {}", reachable(&buttons, None, Some(DISPLAY_LIMIT)));
    Ok(())
}
