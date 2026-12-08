import { readFileSync } from 'fs';
import { fileURLToPath } from 'url';
import { dirname, join } from 'path';

const dir = dirname(fileURLToPath(import.meta.url));
const input = readFileSync(join(dir, '..', 'input.txt'), 'utf-8').trim();

const PINS = new Map([
  [1, [47, 30]],
  [2, [29, 59]],
  [3, [56, 35]],
]);
const TARGET = 2026;

function parse(text) {
  const adj = new Map();
  const link = (a, b) => {
    if (!adj.has(a)) adj.set(a, new Set());
    adj.get(a).add(b);
  };
  for (const line of text.split('\n')) {
    const [from, rest] = line.split('-');
    const a = Number(from);
    for (const part of rest.split(',')) {
      const b = Number(part);
      link(a, b);
      link(b, a);
    }
  }
  return adj;
}

function bfs(adj, start) {
  const dist = new Map([[start, 0]]);
  const queue = [start];
  for (let i = 0; i < queue.length; i++) {
    const node = queue[i];
    for (const next of adj.get(node)) {
      if (!dist.has(next)) {
        dist.set(next, dist.get(node) + 1);
        queue.push(next);
      }
    }
  }
  return dist;
}

const adj = parse(input);
const side = Math.sqrt(adj.size);
const corners = [...adj].filter(([, n]) => n.size === 2).map(([id]) => id);

const fromA = bfs(adj, corners[0]);
const adjacent = corners.slice(1).sort((p, q) => fromA.get(p) - fromA.get(q))[0];
const fromAdjacent = bfs(adj, adjacent);

function part1() {
  const mid = (side - 1) / 2;
  for (const id of adj.keys()) {
    const [x, y] = localCoords(id);
    if (x === mid && y === mid) return id;
  }
}

function localCoords(id) {
  const x = (fromA.get(id) - fromAdjacent.get(id) + side - 1) / 2;
  return [x, fromA.get(id) - x];
}

const ORIENTATIONS = [];
for (const swap of [false, true]) {
  for (const sx of [1, -1]) {
    for (const sy of [1, -1]) {
      ORIENTATIONS.push(([x, y]) => {
        const [p, q] = swap ? [y, x] : [x, y];
        return [sx * p, sy * q];
      });
    }
  }
}

function part2() {
  const pins = [...PINS].map(([id, target]) => ({ local: localCoords(id), target }));
  for (const orient of ORIENTATIONS) {
    const [first, ...rest] = pins;
    const [ox, oy] = orient(first.local);
    const tx = first.target[0] - ox;
    const ty = first.target[1] - oy;
    const fits = rest.every(({ local, target }) => {
      const [x, y] = orient(local);
      return x + tx === target[0] && y + ty === target[1];
    });
    if (fits) {
      const [x, y] = orient(localCoords(TARGET));
      return `${x + tx},${y + ty}`;
    }
  }
}

console.log(`Part 1: ${part1()}`);
console.log(`Part 2: ${part2()}`);
