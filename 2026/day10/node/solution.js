import { readFileSync } from 'fs';
import { fileURLToPath } from 'url';
import { dirname, join } from 'path';

const __dirname = dirname(fileURLToPath(import.meta.url));
const input = readFileSync(join(__dirname, '..', 'input.txt'), 'utf-8').trim();

const MOVES = [[-1, 0], [1, 0], [0, -1], [0, 1]];

// A chamber is one connected area holding a single robot and a single shelter.
// Cells are renumbered 0..n-1 and `next[d][cell]` is where a move in direction d
// leads (the cell itself when blocked by a wall).
function parseChambers(region) {
  const grid = region.split('\n');
  const width = grid[0].length;
  const at = (p) => grid[Math.floor(p / width)][p % width];
  const local = new Map();
  const chambers = [];

  for (let start = 0; start < grid.length * width; start++) {
    if (at(start) === '#' || local.has(start)) continue;

    const cells = [start];
    local.set(start, 0);
    for (let i = 0; i < cells.length; i++) {
      for (const [dr, dc] of MOVES) {
        const q = cells[i] + dr * width + dc;
        if (at(q) !== '#' && !local.has(q)) {
          local.set(q, cells.length);
          cells.push(q);
        }
      }
    }

    const next = MOVES.map(([dr, dc]) =>
      Int32Array.from(cells, (p, i) => local.get(p + dr * width + dc) ?? i));
    chambers.push({
      size: cells.length,
      next,
      robot: cells.findIndex((p) => at(p) === '@'),
      shelter: cells.findIndex((p) => at(p) === 'S'),
    });
  }
  return chambers;
}

// Distance from every cell of the chamber to `target` (moves are reversible).
function distancesTo({ size, next }, target) {
  const dist = new Int32Array(size).fill(-1);
  dist[target] = 0;
  const queue = [target];
  for (let i = 0; i < queue.length; i++) {
    for (const step of next) {
      const q = step[queue[i]];
      if (dist[q] < 0) {
        dist[q] = dist[queue[i]] + 1;
        queue.push(q);
      }
    }
  }
  return dist;
}

// Part 1: robots move one at a time, so each walks its own shortest path.
function individualMoves(chambers) {
  return chambers.reduce((sum, c) => sum + distancesTo(c, c.shelter)[c.robot], 0);
}

// Part 2: every robot gets every instruction. Breadth-first search over the
// joint position of all robots, packed into one mixed-radix number. A state is
// only expanded while the farthest robot can still reach its shelter in the
// moves that remain, which keeps the search tiny; the budget grows until it fits.
function broadcastMoves(chambers) {
  const n = chambers.length;
  const radix = [];
  let total = 1;
  for (const c of chambers) {
    radix.push(total);
    total *= c.size;
  }
  const toShelter = chambers.map((c) => distancesTo(c, c.shelter));
  const start = chambers.reduce((code, c, i) => code + c.robot * radix[i], 0);

  const farthest = (code) => {
    let worst = 0;
    for (let i = 0; i < n; i++) {
      const pos = Math.floor(code / radix[i]) % chambers[i].size;
      worst = Math.max(worst, toShelter[i][pos]);
    }
    return worst;
  };

  const move = (code, d) => {
    let out = code;
    for (let i = 0; i < n; i++) {
      const pos = Math.floor(code / radix[i]) % chambers[i].size;
      out += (chambers[i].next[d][pos] - pos) * radix[i];
    }
    return out;
  };

  for (let budget = farthest(start); ; budget++) {
    const seen = new Set([start]);
    let frontier = [start];
    for (let steps = 0; steps <= budget && frontier.length; steps++) {
      if (frontier.some((code) => farthest(code) === 0)) return steps;
      const upcoming = [];
      for (const code of frontier) {
        for (let d = 0; d < 4; d++) {
          const q = move(code, d);
          if (farthest(q) <= budget - steps - 1 && !seen.has(q)) {
            seen.add(q);
            upcoming.push(q);
          }
        }
      }
      frontier = upcoming;
    }
  }
}

const regions = input.split('\n\n').map(parseChambers);
const product = (fn) => regions.reduce((acc, chambers) => acc * BigInt(fn(chambers)), 1n);

console.log('Part 1:', String(product(individualMoves)));
console.log('Part 2:', String(product(broadcastMoves)));
