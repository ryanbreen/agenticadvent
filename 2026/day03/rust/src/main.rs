use std::fs;

struct Forest {
    size: i32,
    cells: Vec<bool>,
    trees: Vec<(i32, i32)>,
}

impl Forest {
    fn parse(text: &str) -> Self {
        let lines: Vec<&str> = text.lines().filter(|l| !l.is_empty()).collect();
        let size = lines.len() as i32;
        let mut cells = vec![false; (size * size) as usize];
        let mut trees = Vec::new();
        for (y, line) in lines.iter().enumerate() {
            for (x, byte) in line.bytes().enumerate() {
                if byte == b'#' {
                    cells[y * size as usize + x] = true;
                    trees.push((x as i32, y as i32));
                }
            }
        }
        Forest { size, cells, trees }
    }

    fn is_tree(&self, x: i32, y: i32) -> bool {
        (0..self.size).contains(&x)
            && (0..self.size).contains(&y)
            && self.cells[(y * self.size + x) as usize]
    }

    fn count_aligned(&self) -> usize {
        self.trees
            .iter()
            .map(|&(x, y)| {
                (1..self.size - x.max(y))
                    .filter(|&d| {
                        self.is_tree(x + d, y) && self.is_tree(x, y + d) && self.is_tree(x + d, y + d)
                    })
                    .count()
            })
            .sum()
    }

    fn count_all(&self) -> usize {
        let mut directed = 0;
        for &(ax, ay) in &self.trees {
            for &(bx, by) in &self.trees {
                let (dx, dy) = (bx - ax, by - ay);
                if (dx, dy) == (0, 0) {
                    continue;
                }
                if self.is_tree(bx - dy, by + dx) && self.is_tree(ax - dy, ay + dx) {
                    directed += 1;
                }
            }
        }
        directed / 4
    }
}

fn main() {
    let text = fs::read_to_string("../input.txt").expect("failed to read ../input.txt");
    let forest = Forest::parse(&text);
    println!("Part 1: {}", forest.count_aligned());
    println!("Part 2: {}", forest.count_all());
}
