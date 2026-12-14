use std::cmp::Reverse;
use std::collections::{BinaryHeap, HashMap, VecDeque};
use std::fs;

const INF: u64 = u64::MAX / 4;
const EXPANSIONS: u32 = 8;
const ROOT: u8 = b'T';

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Side {
    Left,
    Right,
    Top,
    Bottom,
}

impl Side {
    fn opposite(self) -> Side {
        match self {
            Side::Left => Side::Right,
            Side::Right => Side::Left,
            Side::Top => Side::Bottom,
            Side::Bottom => Side::Top,
        }
    }
}

/// A doorway on the border of a block, indexed along that border in rooms.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
struct Port {
    side: Side,
    index: u64,
}

/// A block of rooms reduced to the distances between its useful border doorways.
struct Block {
    ports: Vec<Port>,
    dist: Vec<Vec<u64>>,
}

impl Block {
    /// Keeps only ports that can reach another port.
    fn compress(ports: Vec<Port>, dist: Vec<Vec<u64>>) -> Block {
        let keep: Vec<usize> = (0..ports.len())
            .filter(|&i| (0..ports.len()).any(|j| j != i && dist[i][j] < INF))
            .collect();
        Block {
            ports: keep.iter().map(|&i| ports[i]).collect(),
            dist: keep
                .iter()
                .map(|&i| keep.iter().map(|&j| dist[i][j]).collect())
                .collect(),
        }
    }
}

struct Room {
    recursive: Vec<Vec<u8>>,
    mundane: Vec<Vec<u8>>,
}

fn parse(text: &str) -> HashMap<u8, Room> {
    let mut rooms = HashMap::new();
    let mut lines = text.lines().peekable();
    while let Some(header) = lines.next() {
        let Some(name) = header.strip_prefix("Room \"").and_then(|h| h.bytes().next()) else {
            continue;
        };
        let mut grids = Vec::new();
        while grids.len() < 2 {
            let grid: Vec<Vec<u8>> = lines
                .by_ref()
                .skip_while(|l| l.is_empty())
                .take_while(|l| !l.is_empty())
                .map(|l| l.bytes().collect())
                .collect();
            grids.push(grid);
        }
        let mundane = grids.pop().unwrap();
        let recursive = grids.pop().unwrap();
        rooms.insert(name, Room { recursive, mundane });
    }
    rooms
}

/// Distances from a start cell to every cell of a mundane room.
fn bfs(grid: &[Vec<u8>], start: (usize, usize)) -> Vec<Vec<u64>> {
    let n = grid.len();
    let mut dist = vec![vec![INF; n]; n];
    dist[start.0][start.1] = 0;
    let mut queue = VecDeque::from([start]);
    while let Some((y, x)) = queue.pop_front() {
        let d = dist[y][x];
        let neighbours = [
            (y.wrapping_sub(1), x),
            (y + 1, x),
            (y, x.wrapping_sub(1)),
            (y, x + 1),
        ];
        for (ny, nx) in neighbours {
            if ny < n && nx < n && grid[ny][nx] == b'.' && dist[ny][nx] == INF {
                dist[ny][nx] = d + 1;
                queue.push_back((ny, nx));
            }
        }
    }
    dist
}

/// A single mundane room: its four doorways and the walking distances between them.
fn room_block(grid: &[Vec<u8>]) -> Block {
    let last = grid.len() - 1;
    let door = |cells: Vec<(usize, usize)>| {
        cells
            .into_iter()
            .find(|&(y, x)| grid[y][x] == b'.')
            .expect("room side without a doorway")
    };
    let doors = [
        (Side::Left, door((0..=last).map(|y| (y, 0)).collect())),
        (Side::Right, door((0..=last).map(|y| (y, last)).collect())),
        (Side::Top, door((0..=last).map(|x| (0, x)).collect())),
        (Side::Bottom, door((0..=last).map(|x| (last, x)).collect())),
    ];
    let ports = doors.iter().map(|&(side, _)| Port { side, index: 0 }).collect();
    let dist = doors
        .iter()
        .map(|&(_, from)| {
            let d = bfs(grid, from);
            doors.iter().map(|&(_, (y, x))| d[y][x]).collect()
        })
        .collect();
    Block::compress(ports, dist)
}

/// Combines a grid of child blocks (each `span` rooms wide) into one larger block.
fn combine(template: &[Vec<u8>], children: &HashMap<u8, Block>, span: u64) -> Block {
    let n = template.len();
    let mut offset = Vec::with_capacity(n * n + 1);
    let mut total = 0;
    for row in template {
        for name in row {
            offset.push(total);
            total += children[name].ports.len();
        }
    }
    offset.push(total);

    let child_at = |cell: usize| &children[&template[cell / n][cell % n]];
    let lookup: Vec<HashMap<Port, usize>> = (0..n * n)
        .map(|cell| {
            child_at(cell)
                .ports
                .iter()
                .enumerate()
                .map(|(i, &p)| (p, i))
                .collect()
        })
        .collect();

    // Each doorway touches at most one doorway of the neighbouring child.
    let mut link = vec![usize::MAX; total];
    let mut border = Vec::new();
    for cell in 0..n * n {
        let (r, c) = (cell / n, cell % n);
        for (i, port) in child_at(cell).ports.iter().enumerate() {
            let node = offset[cell] + i;
            let neighbour = match port.side {
                Side::Left => (c > 0).then(|| cell - 1),
                Side::Right => (c + 1 < n).then(|| cell + 1),
                Side::Top => (r > 0).then(|| cell - n),
                Side::Bottom => (r + 1 < n).then(|| cell + n),
            };
            match neighbour {
                Some(other) => {
                    let facing = Port { side: port.side.opposite(), index: port.index };
                    if let Some(&j) = lookup[other].get(&facing) {
                        link[node] = offset[other] + j;
                    }
                }
                None => {
                    let along = match port.side {
                        Side::Left | Side::Right => r,
                        Side::Top | Side::Bottom => c,
                    } as u64;
                    border.push((node, Port { side: port.side, index: along * span + port.index }));
                }
            }
        }
    }

    let cell_of = |node: usize| offset.partition_point(|&o| o <= node) - 1;
    let mut rows = Vec::with_capacity(border.len());
    for &(source, _) in &border {
        let mut dist = vec![INF; total];
        dist[source] = 0;
        let mut heap = BinaryHeap::from([Reverse((0, source))]);
        while let Some(Reverse((d, u))) = heap.pop() {
            if d > dist[u] {
                continue;
            }
            let cell = cell_of(u);
            let local = u - offset[cell];
            let mut relax = |v: usize, nd: u64| {
                if nd < dist[v] {
                    dist[v] = nd;
                    heap.push(Reverse((nd, v)));
                }
            };
            for (j, &w) in child_at(cell).dist[local].iter().enumerate() {
                if w < INF {
                    relax(offset[cell] + j, d + w);
                }
            }
            if link[u] != usize::MAX {
                relax(link[u], d + 1);
            }
        }
        rows.push(border.iter().map(|&(target, _)| dist[target]).collect::<Vec<_>>());
    }
    Block::compress(border.iter().map(|&(_, p)| p).collect(), rows)
}

fn part1(rooms: &HashMap<u8, Room>) -> u64 {
    let mut blocks: HashMap<u8, Block> = rooms
        .iter()
        .map(|(&name, room)| (name, room_block(&room.mundane)))
        .collect();
    let mut span = 1;
    for _ in 0..=EXPANSIONS {
        blocks = rooms
            .iter()
            .map(|(&name, room)| (name, combine(&room.recursive, &blocks, span)))
            .collect();
        span *= rooms[&ROOT].recursive.len() as u64;
    }
    let root = &blocks[&ROOT];
    let on = |side| (0..root.ports.len()).filter(move |&i| root.ports[i].side == side);
    on(Side::Left)
        .flat_map(|i| on(Side::Right).map(move |j| root.dist[i][j]))
        .min()
        .expect("no route through the workshop")
}

fn part2() -> u64 {
    0
}

fn main() {
    let text = fs::read_to_string("../input.txt").expect("failed to read ../input.txt");
    let rooms = parse(&text);
    println!("Part 1: {}", part1(&rooms));
    println!("Part 2: {}", part2());
}
