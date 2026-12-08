use std::collections::VecDeque;
use std::fs;

/// Undirected wiring graph over light IDs (dense vector indexed by ID).
struct Grid {
    adj: Vec<Vec<usize>>,
    /// IDs that actually appear in the manual.
    ids: Vec<usize>,
}

fn parse(text: &str) -> Grid {
    let mut edges = Vec::new();
    let mut max_id = 0;
    for line in text.lines().filter(|l| !l.trim().is_empty()) {
        let (from, rest) = line.split_once('-').expect("line needs a dash");
        let from: usize = from.trim().parse().expect("bad id");
        max_id = max_id.max(from);
        for to in rest.split(',') {
            let to: usize = to.trim().parse().expect("bad id");
            max_id = max_id.max(to);
            edges.push((from, to));
        }
    }
    let mut adj = vec![Vec::new(); max_id + 1];
    for (a, b) in edges {
        adj[a].push(b);
        adj[b].push(a);
    }
    for list in &mut adj {
        list.sort_unstable();
        list.dedup();
    }
    let ids = (0..adj.len()).filter(|&i| !adj[i].is_empty()).collect();
    Grid { adj, ids }
}

fn bfs(adj: &[Vec<usize>], start: usize) -> Vec<i64> {
    let mut dist = vec![-1; adj.len()];
    let mut queue = VecDeque::from([start]);
    dist[start] = 0;
    while let Some(node) = queue.pop_front() {
        for &next in &adj[node] {
            if dist[next] < 0 {
                dist[next] = dist[node] + 1;
                queue.push_back(next);
            }
        }
    }
    dist
}

/// Recovers (row, col) of every light, up to the grid's own symmetry.
/// Distance from a corner is r + c; from the adjacent corner it is r + (n-1-c).
fn layout(grid: &Grid) -> (Vec<(i64, i64)>, i64) {
    let n = (grid.ids.len() as f64).sqrt().round() as i64;
    let corner = *grid
        .ids
        .iter()
        .find(|&&i| grid.adj[i].len() == 2)
        .expect("no corner");
    let da = bfs(&grid.adj, corner);
    let other = *grid
        .ids
        .iter()
        .find(|&&i| da[i] == n - 1 && grid.adj[i].len() == 2)
        .expect("no adjacent corner");
    let db = bfs(&grid.adj, other);

    let mut pos = vec![(0, 0); grid.adj.len()];
    for &id in &grid.ids {
        let c = (da[id] - db[id] + n - 1) / 2;
        pos[id] = (da[id] - c, c);
    }
    (pos, n)
}

fn part1(pos: &[(i64, i64)], ids: &[usize], n: i64) -> usize {
    let mid = (n - 1) / 2;
    *ids.iter().find(|&&i| pos[i] == (mid, mid)).expect("no middle")
}

/// Solves for the real-world lattice vectors using lights 1, 2 and 3,
/// then maps light `target` into coordinates.
fn part2(pos: &[(i64, i64)], target: usize) -> (i64, i64) {
    let anchors = [(1, (47, 30)), (2, (29, 59)), (3, (56, 35))];
    let (id0, p0) = anchors[0];
    let delta = |id: usize| (pos[id].0 - pos[id0].0, pos[id].1 - pos[id0].1);
    let (a, b) = delta(anchors[1].0);
    let (c, d) = delta(anchors[2].0);
    let det = a * d - b * c;
    assert!(det != 0, "anchors are collinear");

    // grid delta (dr, dc) -> real: dr * u + dc * v, with u and v solved per axis.
    let solve = |x1: i64, x2: i64| {
        let (u, v) = (x1 * d - x2 * b, x2 * a - x1 * c);
        assert!(u % det == 0 && v % det == 0, "non-integer lattice vector");
        (u / det, v / det)
    };
    let (ux, vx) = solve(anchors[1].1 .0 - p0.0, anchors[2].1 .0 - p0.0);
    let (uy, vy) = solve(anchors[1].1 .1 - p0.1, anchors[2].1 .1 - p0.1);

    let (dr, dc) = delta(target);
    (p0.0 + dr * ux + dc * vx, p0.1 + dr * uy + dc * vy)
}

fn main() {
    let text = fs::read_to_string("../input.txt").expect("cannot read ../input.txt");
    let grid = parse(&text);
    let (pos, n) = layout(&grid);
    println!("Part 1: {}", part1(&pos, &grid.ids, n));
    let (x, y) = part2(&pos, 2026);
    println!("Part 2: {x},{y}");
}
