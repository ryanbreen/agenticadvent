import { readFileSync } from 'fs';
import { fileURLToPath } from 'url';
import { dirname, join } from 'path';

const COLORS = 'roygbv';
const __dirname = dirname(fileURLToPath(import.meta.url));
const input = readFileSync(join(__dirname, '..', 'input.txt'), 'utf-8').trim();
const program = [...input].map((c) => COLORS.indexOf(c));

// Distance from position `from` to the next waypoint of color `to` (1..6).
const distance = (from, to) => ((to - from + 5) % 6) + 1;

function part1() {
  let position = 0;
  let total = 0;
  for (const color of program) {
    total += distance(position, color);
    position = color;
  }
  return total;
}

function part2() {
  const counts = new Array(COLORS.length).fill(0);
  for (const color of program) counts[color]++;

  let position = 0;
  let total = 0;
  for (let left = program.length; left > 0; left--) {
    // Furthest available instruction: scan distances from 6 down to 1.
    for (let d = 6; d >= 1; d--) {
      const color = (position + d) % 6;
      if (counts[color] > 0) {
        counts[color]--;
        total += d;
        position = color;
        break;
      }
    }
  }
  return total;
}

console.log(`Part 1: ${part1()}`);
console.log(`Part 2: ${part2()}`);
