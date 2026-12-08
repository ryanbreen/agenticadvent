import { readFileSync } from 'fs';
import { fileURLToPath } from 'url';
import { dirname, join } from 'path';

const __dirname = dirname(fileURLToPath(import.meta.url));
const input = readFileSync(join(__dirname, '..', 'input.txt'), 'utf-8');

const seed = input.match(/Seed:\s*(\w+)/)[1];
const start = Number(input.match(/start:\s*(\d+)/)[1]);
const length = Number(input.match(/length:\s*(\d+)/)[1]);
const OFFSET = 100000000000000;

// Length of the string after n steps: step k appends k letters.
const lengthAfter = (n) => seed.length + (n * (n + 1)) / 2;

// Letter at 0-based index `index` of the infinitely extended string.
// Each appended letter is a copy of an earlier one, so walk back to the seed.
function letterAt(index) {
  while (index >= seed.length) {
    // Smallest step n whose result is longer than index.
    let n = Math.max(1, Math.floor(Math.sqrt(2 * (index - seed.length))) - 1);
    while (lengthAfter(n) <= index) n++;
    while (n > 1 && lengthAfter(n - 1) > index) n--;
    const offsetInStep = index - lengthAfter(n - 1);
    // Step n copies letters n-1 .. 2n-2 in reverse order.
    index = 2 * n - 2 - offsetInStep;
  }
  return seed[index];
}

function password(first) {
  let word = '';
  for (let i = 0; i < length; i++) word += letterAt(first - 1 + i);
  return word;
}

// Part 1
function part1() {
  return password(start);
}

// Part 2
function part2() {
  return password(start + OFFSET);
}

console.log('Part 1:', part1());
console.log('Part 2:', part2());
