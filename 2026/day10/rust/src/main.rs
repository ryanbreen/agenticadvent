use std::collections::{HashMap, VecDeque};
use std::fs;

const MAX_ROBOTS: usize = 16;
const UNREACHABLE: u32 = u32::MAX;

type State = [u16; MAX_ROBOTS];

/// One walled-in region of the input.
struct Region {
    width: usize,
    walls: Vec<bool>,
    robots: Vec<usize>,
    shelters: Vec<usize>,
}

impl Region {
    fn parse(block: &str) -> Region {
        let lines: Vec<&[u8]> = block.lines().map(str::as_bytes).collect();
        let width = lines[0].len();
        let mut region = Region {
            width,
            walls: Vec::new(),
            robots: Vec::new(),
            shelters: Vec::new(),
        };
        for (i, &c) in lines.iter().flat_map(|l| l.iter()).enumerate() {
            region.walls.push(c == b'#');
            match c {
                b'@' => region.robots.push(i),
                b'S' => region.shelters.push(i),
                _ => {}
            }
        }
        region
    }

    /// Cell offsets for up, down, left, right. Regions are walled in, so
    /// stepping from a free cell never leaves the grid.
    fn deltas(&self) -> [isize; 4] {
        let w = self.width as isize;
        [-w, w, -1, 1]
    }

    /// Fewest single-robot moves from `start` to every cell.
    fn distances_from(&self, start: usize) -> Vec<u32> {
        let mut dist = vec![UNREACHABLE; self.walls.len()];
        let mut queue = VecDeque::from([start]);
        dist[start] = 0;
        while let Some(p) = queue.pop_front() {
            for delta in self.deltas() {
                let q = (p as isize + delta) as usize;
                if !self.walls[q] && dist[q] == UNREACHABLE {
                    dist[q] = dist[p] + 1;
                    queue.push_back(q);
                }
            }
        }
        dist
    }

    /// Minimum total moves when every robot is steered on its own: the cheapest
    /// way to assign robots to distinct shelters.
    fn individual_cost(&self) -> u32 {
        let costs: Vec<Vec<u32>> = self
            .robots
            .iter()
            .map(|&r| {
                let dist = self.distances_from(r);
                self.shelters.iter().map(|&s| dist[s]).collect()
            })
            .collect();
        let n = self.shelters.len();
        let mut best = vec![UNREACHABLE; 1 << n];
        best[0] = 0;
        for mask in 0usize..(1 << n) {
            if best[mask] == UNREACHABLE {
                continue;
            }
            let robot = mask.count_ones() as usize;
            if robot == costs.len() {
                continue;
            }
            for (s, &c) in costs[robot].iter().enumerate() {
                if mask & (1 << s) == 0 && c != UNREACHABLE {
                    let next = mask | (1 << s);
                    best[next] = best[next].min(best[mask] + c);
                }
            }
        }
        best.iter()
            .enumerate()
            .filter(|(mask, _)| mask.count_ones() as usize == costs.len())
            .map(|(_, &c)| c)
            .min()
            .unwrap_or(UNREACHABLE)
    }

    /// The state machine of one robot under broadcast moves. Robots start in
    /// separate sealed mazes, so each moves independently of the others.
    fn automaton(&self, robot: usize) -> Automaton {
        let reach = self.distances_from(robot);
        let cells: Vec<usize> = (0..reach.len()).filter(|&p| reach[p] != UNREACHABLE).collect();
        let mut index = vec![u16::MAX; reach.len()];
        for (i, &p) in cells.iter().enumerate() {
            index[p] = i as u16;
        }

        let mut next = vec![vec![0u16; cells.len()]; 4];
        let mut preds: Vec<Vec<u16>> = vec![Vec::new(); cells.len()];
        for (i, &p) in cells.iter().enumerate() {
            for (d, delta) in self.deltas().into_iter().enumerate() {
                let q = (p as isize + delta) as usize;
                let to = if self.walls[q] { i as u16 } else { index[q] };
                next[d][i] = to;
                preds[to as usize].push(i as u16);
            }
        }

        let mut to_goal = vec![UNREACHABLE; cells.len()];
        let mut queue = VecDeque::new();
        for (i, p) in cells.iter().enumerate() {
            if self.shelters.contains(p) {
                to_goal[i] = 0;
                queue.push_back(i);
            }
        }
        while let Some(i) = queue.pop_front() {
            for &j in &preds[i] {
                if to_goal[j as usize] == UNREACHABLE {
                    to_goal[j as usize] = to_goal[i] + 1;
                    queue.push_back(j as usize);
                }
            }
        }
        Automaton {
            start: index[robot],
            next,
            to_goal,
        }
    }

    /// Fewest broadcast instructions that leave every robot on a shelter.
    fn broadcast_cost(&self) -> Option<u32> {
        let automata: Vec<Automaton> = self.robots.iter().map(|&r| self.automaton(r)).collect();
        assert!(automata.len() <= MAX_ROBOTS);
        let mut start: State = [0; MAX_ROBOTS];
        for (slot, a) in start.iter_mut().zip(&automata) {
            *slot = a.start;
        }
        // The slowest robot's remaining distance never overestimates and drops
        // by at most one per instruction, so A* returns the optimum.
        let heuristic = |s: &State| {
            automata
                .iter()
                .zip(s)
                .map(|(a, &i)| a.to_goal[i as usize])
                .max()
                .unwrap_or(0)
        };

        let first = heuristic(&start);
        if first == UNREACHABLE {
            return None;
        }
        let mut best: HashMap<State, u32> = HashMap::from([(start, 0)]);
        let mut buckets: Vec<Vec<(State, u32)>> = vec![Vec::new(); first as usize + 1];
        buckets[first as usize].push((start, 0));

        let mut f = first as usize;
        while f < buckets.len() {
            while let Some((state, g)) = buckets[f].pop() {
                if best[&state] < g {
                    continue;
                }
                if heuristic(&state) == 0 {
                    return Some(g);
                }
                for d in 0..4 {
                    let mut moved = state;
                    for (slot, a) in moved.iter_mut().zip(&automata) {
                        *slot = a.next[d][*slot as usize];
                    }
                    let h = heuristic(&moved);
                    if h == UNREACHABLE || best.get(&moved).is_some_and(|&b| b <= g + 1) {
                        continue;
                    }
                    best.insert(moved, g + 1);
                    let f_next = (g + 1 + h) as usize;
                    if f_next >= buckets.len() {
                        buckets.resize(f_next + 1, Vec::new());
                    }
                    buckets[f_next].push((moved, g + 1));
                }
            }
            f += 1;
        }
        None
    }
}

struct Automaton {
    start: u16,
    next: Vec<Vec<u16>>,
    to_goal: Vec<u32>,
}

fn main() {
    let input = fs::read_to_string("../input.txt").expect("cannot read ../input.txt");
    let regions: Vec<Region> = input
        .trim()
        .split("\n\n")
        .map(Region::parse)
        .collect();

    let part1: u64 = regions.iter().map(|r| r.individual_cost() as u64).product();
    let part2: u64 = regions
        .iter()
        .map(|r| r.broadcast_cost().expect("region cannot be solved") as u64)
        .product();
    println!("Part 1: {part1}");
    println!("Part 2: {part2}");
}
