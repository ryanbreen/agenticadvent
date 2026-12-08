import { readFileSync } from 'fs';
import { fileURLToPath } from 'url';
import { dirname, join } from 'path';

const __dirname = dirname(fileURLToPath(import.meta.url));
const input = readFileSync(join(__dirname, '..', 'input.txt'), 'utf-8');

const MAX_DIGITS = 4;

function parseButton(token) {
  const body = token.slice(1, -1);
  if (body === 'oct') return (n) => Number(n.toString(8));
  if (body === 'bksp') return (n) => Math.floor(n / 10);
  if (body.startsWith('*')) {
    const a = Number(body.slice(1));
    return (n) => n * a;
  }
  if (body.startsWith('/')) {
    const a = Number(body.slice(1));
    return (n) => Math.floor(n / a);
  }
  if (body.includes('->')) {
    const [from, to] = body.split('->');
    return (n) => Number(String(n).replaceAll(from, to));
  }
  return (n) => Number(n === 0 ? body : `${n}${body}`);
}

const buttons = input.match(/\[[^\]]+\]/g).map(parseButton);
const fits = (n) => String(n).length <= MAX_DIGITS;

// Breadth-first search from 0; returns the sum of all distinct reachable values.
function sumReachable(maxPresses, accept) {
  const seen = new Set([0]);
  let frontier = [0];
  for (let step = 0; step < maxPresses && frontier.length > 0; step++) {
    const next = [];
    for (const n of frontier) {
      for (const press of buttons) {
        const m = press(n);
        if (accept(m) && !seen.has(m)) {
          seen.add(m);
          next.push(m);
        }
      }
    }
    frontier = next;
  }
  let sum = 0;
  for (const n of seen) sum += n;
  return sum;
}

console.log('Part 1:', sumReachable(3, () => true));
console.log('Part 2:', sumReachable(Infinity, fits));
