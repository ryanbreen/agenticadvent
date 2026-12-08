import { readFileSync } from 'fs';
import { fileURLToPath } from 'url';
import { dirname, join } from 'path';

const __dirname = dirname(fileURLToPath(import.meta.url));
const input = readFileSync(join(__dirname, '..', 'input.txt'), 'utf-8').trim();

const counts = new Map();
for (const line of input.split('\n')) {
  const id = Number(line);
  counts.set(id, (counts.get(id) ?? 0) + 1);
}

const byFrequency = [...counts].sort((a, b) => b[1] - a[1]);
const product = (entries) => entries.reduce((acc, [id]) => acc * id, 1);

// Part 1
function part1() {
  return product(byFrequency.slice(0, 3));
}

// Part 2
function part2() {
  return product(byFrequency.slice(-3));
}

console.log('Part 1:', part1());
console.log('Part 2:', part2());
