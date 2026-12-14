import { readFileSync } from 'fs';
import { fileURLToPath } from 'url';
import { dirname, join } from 'path';

const __dirname = dirname(fileURLToPath(import.meta.url));
const input = readFileSync(join(__dirname, '..', 'input.txt'), 'utf-8').trim();

const EXPANSIONS = 8;
const [N, S, W, E] = [0, 1, 2, 3];
const OPPOSITE = [S, N, E, W];

// A block is a deployed room at some recursion depth. Because every mundane
// room has a single opening per wall, only a handful of border openings
// ("ports") of any block can reach another port, so a block is summarised by
// its ports { side, pos } and the shortest distances between them.
// A depth-k block's side has 19^k positions; an opening is identified by pos.

const parse = (text) => {
  const chunks = text.split(/\n\s*\n/).map((chunk) => chunk.trim().split('\n'));
  const rooms = new Map();
  for (let i = 0; i + 2 < chunks.length; i += 3) {
    rooms.set(chunks[i][0][6], { names: chunks[i + 1], walls: chunks[i + 2] });
  }
  return rooms;
};

const bfs = (walls, start) => {
  const size = walls.length;
  const dist = new Map([[start, 0]]);
  const queue = [start];
  for (const cell of queue) {
    const [r, c] = [Math.floor(cell / size), cell % size];
    for (const [nr, nc] of [[r - 1, c], [r + 1, c], [r, c - 1], [r, c + 1]]) {
      const next = nr * size + nc;
      if (walls[nr]?.[nc] === '.' && !dist.has(next)) {
        dist.set(next, dist.get(cell) + 1);
        queue.push(next);
      }
    }
  }
  return dist;
};

// Depth-0 block: the mundane room itself, with its four doors as ports.
const mundaneBlock = ({ walls }) => {
  const last = walls.length - 1;
  const doorCell = (side) => {
    const at = (i) => [[0, i], [last, i], [i, 0], [i, last]][side];
    for (let i = 0; i <= last; i++) {
      const [r, c] = at(i);
      if (walls[r][c] === '.') return r * walls.length + c;
    }
    return -1;
  };
  const doors = [N, S, W, E].map(doorCell);
  const ports = [];
  const edges = [];
  doors.forEach((door, side) => {
    if (door < 0) return;
    const dist = bfs(walls, door);
    doors.forEach((other, otherSide) => {
      if (otherSide !== side && dist.has(other)) edges.push([side, otherSide, dist.get(other)]);
    });
  });
  for (const side of [N, S, W, E]) {
    if (edges.some(([a, b]) => a === side || b === side)) ports.push({ side, pos: 0 });
  }
  const dist = ports.map((_, i) => ports.map((_, j) => (i === j ? 0 : Infinity)));
  for (const [a, b, d] of edges) {
    dist[ports.findIndex((p) => p.side === a)][ports.findIndex((p) => p.side === b)] = d;
  }
  return { ports, dist };
};

class MinHeap {
  items = [];
  push(item) {
    const items = this.items;
    items.push(item);
    for (let i = items.length - 1; i > 0;) {
      const parent = (i - 1) >> 1;
      if (items[parent][0] <= items[i][0]) break;
      [items[parent], items[i]] = [items[i], items[parent]];
      i = parent;
    }
  }
  pop() {
    const items = this.items;
    const top = items[0];
    const last = items.pop();
    if (items.length > 0) {
      items[0] = last;
      for (let i = 0; ;) {
        let smallest = i;
        for (const child of [2 * i + 1, 2 * i + 2]) {
          if (child < items.length && items[child][0] < items[smallest][0]) smallest = child;
        }
        if (smallest === i) break;
        [items[smallest], items[i]] = [items[i], items[smallest]];
        i = smallest;
      }
    }
    return top;
  }
  get size() {
    return this.items.length;
  }
}

const dijkstra = (adjacency, source) => {
  const dist = new Map([[source, 0]]);
  const heap = new MinHeap();
  heap.push([0, source]);
  while (heap.size > 0) {
    const [d, node] = heap.pop();
    if (d > dist.get(node)) continue;
    for (const [next, weight] of adjacency.get(node) ?? []) {
      if (d + weight < (dist.get(next) ?? Infinity)) {
        dist.set(next, d + weight);
        heap.push([d + weight, next]);
      }
    }
  }
  return dist;
};

// Build the block for `room` one recursion level up from `children`
// (blocks keyed by room name), where each child side has `span` positions.
const expand = (room, children, span) => {
  const size = room.names.length;
  const last = size - 1;
  const cells = room.names.map((row) => [...row].map((name) => children.get(name)));

  // Nodes are numbered per (row, col, child port); `lookup` finds a neighbour's port.
  const nodeIds = new Map();
  const nodeOf = (r, c, side, pos) => {
    const key = `${r},${c},${side},${pos}`;
    if (!nodeIds.has(key)) nodeIds.set(key, nodeIds.size);
    return nodeIds.get(key);
  };
  const adjacency = new Map();
  const link = (a, b, weight) => {
    if (!adjacency.has(a)) adjacency.set(a, []);
    adjacency.get(a).push([b, weight]);
  };
  const border = [];

  cells.forEach((row, r) => row.forEach((child, c) => {
    child.ports.forEach(({ side, pos }, i) => {
      const node = nodeOf(r, c, side, pos);
      child.ports.forEach((other, j) => {
        if (i !== j && child.dist[i][j] < Infinity) {
          link(node, nodeOf(r, c, other.side, other.pos), child.dist[i][j]);
        }
      });
      const [nr, nc] = [[r - 1, c], [r + 1, c], [r, c - 1], [r, c + 1]][side];
      const neighbour = cells[nr]?.[nc];
      if (neighbour?.ports.some((p) => p.side === OPPOSITE[side] && p.pos === pos)) {
        link(node, nodeOf(nr, nc, OPPOSITE[side], pos), 1);
      } else if (!neighbour) {
        const along = side < W ? c : r;
        border.push({ node, side, pos: along * span + pos });
      }
    });
  }));

  const reach = border.map(({ node }) => dijkstra(adjacency, node));
  const live = border.filter((_, i) => border.some((other, j) => j !== i && reach[i].has(other.node)));
  const ports = live.map(({ side, pos }) => ({ side, pos }));
  const dist = live.map(({ node }) => {
    const from = reach[border.findIndex((b) => b.node === node)];
    return live.map((other) => from.get(other.node) ?? Infinity);
  });
  return { ports, dist };
};

const shortestLeftToRight = ({ ports, dist }) => {
  let best = Infinity;
  ports.forEach((from, i) => {
    ports.forEach((to, j) => {
      if (from.side === W && to.side === E) best = Math.min(best, dist[i][j]);
    });
  });
  return best;
};

// Part 1
const part1 = () => {
  const rooms = parse(input);
  let blocks = new Map([...rooms].map(([name, room]) => [name, mundaneBlock(room)]));
  let span = 1;
  for (let level = 0; level <= EXPANSIONS; level++) {
    const children = blocks;
    blocks = new Map([...rooms].map(([name, room]) => [name, expand(room, children, span)]));
    span *= rooms.get('T').names.length;
  }
  return shortestLeftToRight(blocks.get('T'));
};

// Part 2 - the final day's free star, nothing to compute
const part2 = () => 0;

console.log('Part 1:', part1());
console.log('Part 2:', part2());
