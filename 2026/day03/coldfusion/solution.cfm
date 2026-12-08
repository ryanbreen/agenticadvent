<cfscript>
inputPath = getDirectoryFromPath(getCurrentTemplatePath()) & "../input.txt";
rows = listToArray(fileRead(inputPath).trim(), chr(10));
size = len(rows[1]);

// grid[y * size + x + 1] is true where a tree stands
grid = [];
trees = [];
for (y = 0; y < size; y++) {
    for (x = 0; x < size; x++) {
        isTree = mid(rows[y + 1], x + 1, 1) == "##";
        arrayAppend(grid, isTree);
        if (isTree) arrayAppend(trees, [x, y]);
    }
}

// Every square has exactly one edge vector (a, b) with a > 0, b >= 0 when
// walked counter-clockwise, so each square is counted once from its start tree.
// With axisOnly, only b = 0 is considered (grid-aligned squares).
// The loop bounds keep all four corners inside the grid.
function countSquares(axisOnly) {
    var count = 0;
    var last = size - 1;
    for (var t in trees) {
        var px = t[1];
        var py = t[2];
        var maxA = min(last - px, last - py);
        for (var a = 1; a <= maxA; a++) {
            var maxB = axisOnly ? 0 : min(px, last - py - a);
            for (var b = 0; b <= maxB; b++) {
                if (grid[(py + b) * size + px + a + 1]
                    && grid[(py + a) * size + px - b + 1]
                    && grid[(py + b + a) * size + px + a - b + 1]) {
                    count++;
                }
            }
        }
    }
    return count;
}

writeOutput("Part 1: #countSquares(true)##chr(10)#Part 2: #countSquares(false)##chr(10)#");
</cfscript>
