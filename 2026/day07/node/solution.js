import { readFileSync } from 'fs';
import { fileURLToPath } from 'url';
import { dirname, join } from 'path';

const dir = dirname(fileURLToPath(import.meta.url));
const lines = readFileSync(join(dir, '..', 'input.txt'), 'utf-8').trim().split('\n');

const index = new Map();
const id = (name) => {
  if (!index.has(name)) index.set(name, index.size);
  return index.get(name);
};

// Every instruction is a linear equation: sum(coef * location) = value, per axis.
const equations = [];
for (const line of lines) {
  let m;
  if ((m = line.match(/^(\w+) is at (-?\d+),(-?\d+)$/))) {
    equations.push({ terms: [[id(m[1]), 1]], value: [+m[2], +m[3]] });
  } else if ((m = line.match(/^(\w+) is ([-+]\d+),([-+]\d+) from (\w+)$/))) {
    equations.push({ terms: [[id(m[1]), 1], [id(m[4]), -1]], value: [+m[2], +m[3]] });
  } else if ((m = line.match(/^(\w+) is between (\w+) and (\w+)$/))) {
    equations.push({ terms: [[id(m[1]), 2], [id(m[2]), -1], [id(m[3]), -1]], value: [0, 0] });
  }
}

const n = index.size;
const EPS = 1e-9;

// Gauss-Jordan elimination over both axes at once; returns the rows reduced to
// pivot form so a location is determined iff its row has no other variables.
function solve() {
  const rows = equations.map(({ terms, value }) => {
    const row = new Float64Array(n + 2);
    for (const [v, c] of terms) row[v] += c;
    row[n] = value[0];
    row[n + 1] = value[1];
    return row;
  });
  const pivotRowOf = new Array(n).fill(-1);
  let next = 0;
  for (let col = 0; col < n && next < rows.length; col++) {
    let best = next;
    for (let r = next + 1; r < rows.length; r++) {
      if (Math.abs(rows[r][col]) > Math.abs(rows[best][col])) best = r;
    }
    if (Math.abs(rows[best][col]) < EPS) continue;
    [rows[next], rows[best]] = [rows[best], rows[next]];
    const pivot = rows[next][col];
    for (let k = col; k < n + 2; k++) rows[next][k] /= pivot;
    for (let r = 0; r < rows.length; r++) {
      if (r === next) continue;
      const f = rows[r][col];
      if (Math.abs(f) < EPS) continue;
      for (let k = col; k < n + 2; k++) rows[r][k] -= f * rows[next][k];
    }
    pivotRowOf[col] = next++;
  }
  return (name) => {
    const col = index.get(name);
    const row = rows[pivotRowOf[col]];
    if (!row) return undefined;
    for (let k = 0; k < n; k++) if (k !== col && Math.abs(row[k]) > EPS) return undefined;
    return [Math.round(row[n]), Math.round(row[n + 1])];
  };
}

const locate = solve();
console.log(`Part 1: ${locate('SHOVEL')}`);
console.log(`Part 2: ${locate('X')}`);
