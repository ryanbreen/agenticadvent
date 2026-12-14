import { readFileSync } from 'fs';
import { fileURLToPath } from 'url';
import { dirname, join } from 'path';

const __dirname = dirname(fileURLToPath(import.meta.url));
const rows = readFileSync(join(__dirname, '..', 'input.txt'), 'utf-8').trim().split('\n');

const UNKNOWN = 0;
const YES = 1;
const NO = -1;

// Print time per shape, and which sides (up, right, down, left) it connects.
const COST = { '|': 2, '-': 3, F: 5, 7: 7, L: 11, J: 13 };
const SIDES = {
  '|': [1, 0, 1, 0],
  '-': [0, 1, 0, 1],
  F: [0, 1, 1, 0],
  7: [0, 0, 1, 1],
  L: [1, 1, 0, 0],
  J: [1, 0, 0, 1],
};
const SHAPE_BY_SIDES = new Map(Object.entries(SIDES).map(([ch, s]) => [s.join(''), ch]));

// The board is padded with a ring of obstructions so every cell has four neighbours.
const H = rows.length + 2;
const W = rows[0].length + 2;
const N = H * W;
const grid = Array.from({ length: N }, () => '#');
rows.forEach((row, r) => [...row].forEach((ch, c) => (grid[(r + 1) * W + c + 1] = ch)));

// Edge ids: horizontal edge (r,c)-(r,c+1) is r*W+c, vertical (r,c)-(r+1,c) is N+r*W+c.
const edgeEnds = (e) => (e < N ? [e, e + 1] : [e - N, e - N + W]);
const cellEdges = (i) => [N + i - W, i, N + i, i - 1]; // up, right, down, left

class Board {
  edges = new Int8Array(2 * N);
  other = Int32Array.from({ length: N }, (_, i) => i); // far end of the path ending at i
  trail = [];
  otherTrail = [];
  queue = [];
  yesCount = 0;
  cells = grid.filter((ch) => ch !== '#').length;

  constructor() {
    for (let i = 0; i < N; i++) {
      if (grid[i] === '#') {
        cellEdges(i).forEach((e) => this.set(e, NO));
      } else if (grid[i] !== '.') {
        cellEdges(i).forEach((e, side) => this.set(e, SIDES[grid[i]][side] ? YES : NO));
      }
    }
    this.queue.length = 0;
    for (let i = 0; i < N; i++) if (grid[i] !== '#') this.queue.push(i);
  }

  set(e, value) {
    if (this.edges[e] !== UNKNOWN) return this.edges[e] === value;
    this.edges[e] = value;
    this.trail.push(e);
    const [a, b] = edgeEnds(e);
    if (value === YES) {
      this.yesCount++;
      const ea = this.other[a];
      const eb = this.other[b];
      if (ea === b) {
        if (this.yesCount !== this.cells) return false; // closed a loop that misses cells
      } else {
        this.otherTrail.push(ea, this.other[ea], eb, this.other[eb]);
        this.other[ea] = eb;
        this.other[eb] = ea;
      }
    }
    this.queue.push(a, b);
    return true;
  }

  // Applies the "exactly two connections per trace" rule until nothing changes.
  propagate() {
    const { edges, queue } = this;
    while (queue.length) {
      const i = queue.pop();
      if (grid[i] === '#') continue;
      const around = cellEdges(i);
      let yes = 0;
      let unknown = 0;
      for (const e of around) {
        if (edges[e] === YES) yes++;
        else if (edges[e] === UNKNOWN) unknown++;
      }
      if (yes > 2 || yes + unknown < 2) return false;
      if (unknown === 0 || (yes < 2 && yes + unknown > 2)) continue;
      const value = yes === 2 ? NO : YES;
      for (const e of around) {
        if (edges[e] === UNKNOWN && !this.set(e, value)) return false;
      }
    }
    return true;
  }

  mark() {
    return [this.trail.length, this.otherTrail.length, this.yesCount];
  }

  undo([trailLen, otherLen, yesCount]) {
    while (this.trail.length > trailLen) this.edges[this.trail.pop()] = UNKNOWN;
    const t = this.otherTrail;
    while (t.length > otherLen) {
      const d = t.length;
      this.other[t[d - 2]] = t[d - 1];
      this.other[t[d - 4]] = t[d - 3];
      t.length -= 4;
    }
    this.yesCount = yesCount;
    this.queue.length = 0;
  }

  // Prefers an open path end, so the search grows loops instead of guessing blindly.
  pickEdge() {
    let fallback = -1;
    for (let i = 0; i < N; i++) {
      if (grid[i] === '#') continue;
      let yes = 0;
      let open = -1;
      for (const e of cellEdges(i)) {
        if (this.edges[e] === YES) yes++;
        else if (this.edges[e] === UNKNOWN && open < 0) open = e;
      }
      if (open < 0) continue;
      if (yes === 1) return open;
      if (fallback < 0) fallback = open;
    }
    return fallback;
  }

  solve() {
    const e = this.pickEdge();
    if (e < 0) return true;
    for (const value of [YES, NO]) {
      const saved = this.mark();
      if (this.set(e, value) && this.propagate() && this.solve()) return true;
      this.undo(saved);
    }
    return false;
  }

  printTime() {
    let total = 0;
    for (let i = 0; i < N; i++) {
      if (grid[i] === '#') continue;
      const sides = cellEdges(i).map((e) => (this.edges[e] === YES ? 1 : 0));
      const shape = SHAPE_BY_SIDES.get(sides.join(''));
      if (!shape) continue;
      const r = Math.floor(i / W) - 1;
      const c = (i % W) - 1;
      total += COST[shape] * (1 + r + 1000 * c);
    }
    return total;
  }
}

const board = new Board();
board.propagate();
const part1 = board.printTime();
board.solve();
const part2 = board.printTime();

console.log('Part 1:', part1);
console.log('Part 2:', part2);
