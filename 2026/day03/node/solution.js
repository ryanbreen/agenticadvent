import { readFileSync } from 'fs';
import { fileURLToPath } from 'url';
import { dirname, join } from 'path';

const __dirname = dirname(fileURLToPath(import.meta.url));
const input = readFileSync(join(__dirname, '..', 'input.txt'), 'utf-8').trim();

const rows = input.split('\n');
const height = rows.length;
const width = rows[0].length;

const grid = new Uint8Array(width * height);
const trees = [];
rows.forEach((row, y) => {
  for (let x = 0; x < width; x++) {
    if (row[x] === '#') {
      grid[y * width + x] = 1;
      trees.push([x, y]);
    }
  }
});

const isTree = (x, y) =>
  x >= 0 && x < width && y >= 0 && y < height && grid[y * width + x] === 1;

// Treat every ordered pair of trees as a directed edge and rotate it a quarter
// turn to find the other two corners. Each square is found once per edge (4x).
function countSquares(axisAlignedOnly) {
  let found = 0;
  for (const [px, py] of trees) {
    for (const [qx, qy] of trees) {
      const dx = qx - px;
      const dy = qy - py;
      if (dx === 0 && dy === 0) continue;
      if (axisAlignedOnly && dx !== 0 && dy !== 0) continue;
      if (isTree(px - dy, py + dx) && isTree(qx - dy, qy + dx)) found++;
    }
  }
  return found / 4;
}

console.log(`Part 1: ${countSquares(true)}`);
console.log(`Part 2: ${countSquares(false)}`);
