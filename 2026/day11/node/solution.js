import { readFileSync } from 'fs';
import { fileURLToPath } from 'url';
import { dirname, join } from 'path';

const __dirname = dirname(fileURLToPath(import.meta.url));
const input = readFileSync(join(__dirname, '..', 'input.txt'), 'utf-8').trim();

const LINE = /^acc = (?:acc \+ (-?\d+)|(-?\d+) - acc)(?: if acc ([<>]) (-?\d+))?$/;

const program = input.split('\n').map((line) => {
  const [, add, sub, op, limit] = line.match(LINE);
  const flip = sub !== undefined;
  return {
    flip,
    x: Number(flip ? sub : add),
    op,
    limit: Number(limit),
  };
});

// The range of accumulator values on which an instruction runs, as [lo, hi].
function activeRange({ op, limit }) {
  if (op === '<') return [-Infinity, limit - 1];
  if (op === '>') return [limit + 1, Infinity];
  return [-Infinity, Infinity];
}

function run(acc) {
  for (const ins of program) {
    const [lo, hi] = activeRange(ins);
    if (acc >= lo && acc <= hi) acc = ins.flip ? ins.x - acc : acc + ins.x;
  }
  return acc;
}

// Sort and merge touching integer intervals.
function normalize(intervals) {
  intervals.sort((a, b) => a[0] - b[0]);
  const merged = [];
  for (const [lo, hi] of intervals) {
    const last = merged[merged.length - 1];
    if (last && lo <= last[1] + 1) last[1] = Math.max(last[1], hi);
    else merged.push([lo, hi]);
  }
  return merged;
}

// Intersect each interval with [lo, hi].
function clip(intervals, lo, hi) {
  const out = [];
  for (const [a, b] of intervals) {
    const s = Math.max(a, lo);
    const e = Math.min(b, hi);
    if (s <= e) out.push([s, e]);
  }
  return out;
}

// Every input that ends in one of `targets` after running one instruction.
function preimage(targets, ins) {
  const [lo, hi] = activeRange(ins);
  const moved = targets.map(([a, b]) => (ins.flip ? [ins.x - b, ins.x - a] : [a - ins.x, b - ins.x]));
  return normalize([
    ...clip(targets, -Infinity, lo - 1),
    ...clip(targets, hi + 1, Infinity),
    ...clip(moved, lo, hi),
  ]);
}

function part1() {
  return run(2026);
}

function part2() {
  let locations = [[2026, 2026]];
  for (let i = program.length - 1; i >= 0; i--) locations = preimage(locations, program[i]);
  return locations.reduce((sum, [a, b]) => sum + (b - a + 1), 0);
}

console.log(`Part 1: ${part1()}`);
console.log(`Part 2: ${part2()}`);
