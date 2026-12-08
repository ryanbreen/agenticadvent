import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { dirname, join } from 'node:path';

const dir = dirname(fileURLToPath(import.meta.url));
const input = readFileSync(join(dir, '..', 'input.txt'), 'utf-8');
const lines = input.split('\n').map((l) => l.trim()).filter(Boolean);

// Smallest period p such that all known colors at equal positions mod p agree.
function minInstructions(code) {
  const n = code.length;
  const slots = new Uint8Array(n);
  for (let p = 1; p < n; p++) {
    slots.fill(0, 0, p);
    let ok = true;
    for (let i = 0; i < n; i++) {
      const c = code.charCodeAt(i);
      if (c === 63) continue; // '?'
      const j = i % p;
      if (slots[j] === 0) slots[j] = c;
      else if (slots[j] !== c) {
        ok = false;
        break;
      }
    }
    if (ok) return p;
  }
  return Math.max(n, 1);
}

const part1 = lines.reduce((sum, line) => sum + minInstructions(line), 0);
const part2 = minInstructions(lines.join(''));

console.log(`Part 1: ${part1}`);
console.log(`Part 2: ${part2}`);
