use std::fs;
use std::process;

const N: u8 = 1;
const E: u8 = 2;
const S: u8 = 4;
const W: u8 = 8;
const DIRS: [(u8, isize, isize); 4] = [(N, -1, 0), (E, 0, 1), (S, 1, 0), (W, 0, -1)];

/// Each trace shape as (symbol, connected directions, base print time).
const SHAPES: [(u8, u8, u64); 6] = [
    (b'|', N | S, 2),
    (b'-', E | W, 3),
    (b'F', S | E, 5),
    (b'7', S | W, 7),
    (b'L', N | E, 11),
    (b'J', N | W, 13),
];
const ALL_SHAPES: u8 = 0b11_1111;

fn opposite(dir: u8) -> u8 {
    ((dir << 2) | (dir >> 2)) & 0xF
}

/// Directions in which at least one shape of the candidate set connects.
fn possible_dirs(shapes: u8) -> u8 {
    SHAPES
        .iter()
        .enumerate()
        .filter(|(i, _)| shapes >> i & 1 != 0)
        .fold(0, |acc, (_, s)| acc | s.1)
}

/// Directions in which every shape of the candidate set connects.
fn certain_dirs(shapes: u8) -> u8 {
    SHAPES
        .iter()
        .enumerate()
        .filter(|(i, _)| shapes >> i & 1 != 0)
        .fold(0xF, |acc, (_, s)| acc & s.1)
}

#[derive(Clone)]
struct Board {
    width: usize,
    height: usize,
    wall: Vec<bool>,
    /// Bitset over `SHAPES` of the shapes each tile may still take.
    shapes: Vec<u8>,
}

impl Board {
    fn parse(text: &str) -> Self {
        let rows: Vec<&[u8]> = text.lines().map(str::as_bytes).collect();
        let height = rows.len();
        let width = rows.first().map_or(0, |r| r.len());
        let mut wall = Vec::with_capacity(width * height);
        let mut shapes = Vec::with_capacity(width * height);
        for &tile in rows.iter().flat_map(|r| r.iter()) {
            wall.push(tile == b'#');
            shapes.push(match tile {
                b'#' => 0,
                b'.' => ALL_SHAPES,
                _ => 1 << SHAPES.iter().position(|s| s.0 == tile).expect("unknown tile"),
            });
        }
        Board { width, height, wall, shapes }
    }

    fn neighbor(&self, idx: usize, (_, dr, dc): (u8, isize, isize)) -> Option<usize> {
        let row = (idx / self.width).checked_add_signed(dr)?;
        let col = (idx % self.width).checked_add_signed(dc)?;
        (row < self.height && col < self.width).then(|| row * self.width + col)
    }

    /// Whether `shape` is consistent with the neighbors of tile `idx`.
    fn fits(&self, idx: usize, shape_dirs: u8) -> bool {
        DIRS.iter().all(|&dir| {
            let back = opposite(dir.0);
            let open = self
                .neighbor(idx, dir)
                .filter(|&j| !self.wall[j])
                .map(|j| (possible_dirs(self.shapes[j]) & back != 0, certain_dirs(self.shapes[j]) & back != 0));
            if shape_dirs & dir.0 != 0 {
                matches!(open, Some((true, _)))
            } else {
                !matches!(open, Some((_, true)))
            }
        })
    }

    /// Narrows every tile to a fixed point; false if some tile has no shape left.
    fn propagate(&mut self) -> bool {
        let mut pending: Vec<usize> = (0..self.shapes.len()).filter(|&i| !self.wall[i]).collect();
        self.propagate_from(&mut pending)
    }

    /// Like `propagate`, but only revisits tiles reachable from `pending` changes.
    fn propagate_from(&mut self, pending: &mut Vec<usize>) -> bool {
        while let Some(idx) = pending.pop() {
            let current = self.shapes[idx];
            let narrowed = (0..SHAPES.len())
                .filter(|&i| current >> i & 1 != 0 && self.fits(idx, SHAPES[i].1))
                .fold(0u8, |acc, i| acc | 1 << i);
            if narrowed == 0 {
                return false;
            }
            if narrowed != current {
                self.shapes[idx] = narrowed;
                let around = DIRS.iter().filter_map(|&d| self.neighbor(idx, d));
                pending.extend(around.filter(|&j| !self.wall[j]));
            }
        }
        true
    }

    /// Total print time of every tile whose shape is already determined.
    fn print_time(&self) -> u64 {
        self.shapes
            .iter()
            .enumerate()
            .filter(|(_, s)| s.count_ones() == 1)
            .map(|(idx, s)| {
                let factor = 1 + (idx / self.width) as u64 + 1000 * (idx % self.width) as u64;
                SHAPES[s.trailing_zeros() as usize].2 * factor
            })
            .sum()
    }

    /// Index of the root of `idx` in a union-find forest, halving paths as it goes.
    fn find(parent: &mut [usize], mut idx: usize) -> usize {
        while parent[idx] != idx {
            parent[idx] = parent[parent[idx]];
            idx = parent[idx];
        }
        idx
    }

    /// False if the certain connections already close a loop that misses some tile.
    fn no_premature_loop(&self) -> bool {
        let total = self.wall.iter().filter(|&&w| !w).count();
        let mut parent: Vec<usize> = (0..self.wall.len()).collect();
        let mut size = vec![1usize; self.wall.len()];
        for idx in (0..self.wall.len()).filter(|&i| !self.wall[i]) {
            let certain = certain_dirs(self.shapes[idx]);
            for dir in [E, S] {
                if certain & dir == 0 {
                    continue;
                }
                let other = self.neighbor(idx, DIRS[dir.trailing_zeros() as usize]).unwrap();
                let (a, b) = (Self::find(&mut parent, idx), Self::find(&mut parent, other));
                if a == b {
                    if size[a] != total {
                        return false;
                    }
                } else {
                    parent[a] = b;
                    size[b] += size[a];
                }
            }
        }
        true
    }

    /// Depth-first search over ambiguous tiles for a single closed loop.
    /// Expects `self` to be at a propagation fixed point.
    fn solve_loop(self) -> Option<Board> {
        if !self.no_premature_loop() {
            return None;
        }
        let Some(idx) = (0..self.shapes.len()).find(|&i| self.shapes[i].count_ones() > 1) else {
            return Some(self);
        };
        let options = self.shapes[idx];
        (0..SHAPES.len()).filter(|&i| options >> i & 1 != 0).find_map(|i| {
            let mut branch = self.clone();
            branch.shapes[idx] = 1 << i;
            let mut pending = vec![idx];
            let around = DIRS.iter().filter_map(|&d| branch.neighbor(idx, d));
            pending.extend(around.filter(|&j| !branch.wall[j]));
            if branch.propagate_from(&mut pending) {
                branch.solve_loop()
            } else {
                None
            }
        })
    }
}

fn main() {
    let text = fs::read_to_string("../input.txt").unwrap_or_else(|e| {
        eprintln!("cannot read ../input.txt: {e}");
        process::exit(1);
    });
    let mut board = Board::parse(&text);
    if !board.propagate() {
        eprintln!("input is contradictory");
        process::exit(1);
    }
    println!("Part 1: {}", board.print_time());    match board.solve_loop() {
        Some(solved) => println!("Part 2: {}", solved.print_time()),
        None => {
            eprintln!("no single loop exists");
            process::exit(1);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const EXAMPLE: &str = "...#..\n......\nF...F.\nL..7..\n......\n...#..\n";

    #[test]
    fn example_part1() {
        let mut board = Board::parse(EXAMPLE);
        assert!(board.propagate());
        assert_eq!(board.print_time(), 290521);
    }

    #[test]
    fn example_part2() {
        let mut board = Board::parse(EXAMPLE);
        assert!(board.propagate());
        assert_eq!(board.solve_loop().unwrap().print_time(), 662985);
    }
}
