<cfscript>
// Part 1 assigns each robot its own shelter at the lowest total walking cost
// (bitmask DP over BFS distances). Part 2 broadcasts every instruction to all
// robots, searched with A* over the sorted set of robot positions.
// Cells are 1-based (row * width + col + 1); 0 means "wall" in a move table.

UNREACHABLE = 1000000;
dirRow = [-1, 1, 0, 0];
dirCol = [0, 0, -1, 1];

function parseRegion(block) {
    var rows = listToArray(block, chr(10));
    var region = {width: len(rows[1]), cells: [], robots: [], shelters: []};
    var cell = 0;
    for (var row in rows) {
        for (var ch in row.split("")) {
            cell++;
            region.cells.append(ch != "##");
            if (ch == "@") region.robots.append(cell);
            if (ch == "S") region.shelters.append(cell);
        }
    }
    return region;
}

// moves[cell][direction] is the neighbouring open cell, or 0 when blocked.
function buildMoves(region) {
    var width = region.width;
    var moves = [];
    for (var cell = 1; cell <= arrayLen(region.cells); cell++) {
        var options = [0, 0, 0, 0];
        if (region.cells[cell]) {
            var row = int((cell - 1) / width);
            var col = (cell - 1) % width;
            for (var d = 1; d <= 4; d++) {
                var r = row + dirRow[d];
                var c = col + dirCol[d];
                if (r >= 0 && c >= 0 && c < width) {
                    var neighbour = r * width + c + 1;
                    if (neighbour <= arrayLen(region.cells) && region.cells[neighbour]) {
                        options[d] = neighbour;
                    }
                }
            }
        }
        moves.append(options);
    }
    return moves;
}

// Breadth-first walking distance from one cell to every cell.
function distancesFrom(moves, start) {
    var dist = [];
    dist.resize(arrayLen(moves));
    arraySet(dist, 1, arrayLen(moves), UNREACHABLE);
    dist[start] = 0;
    var queue = [start];
    var head = 1;
    while (head <= arrayLen(queue)) {
        var cell = queue[head++];
        for (var next in moves[cell]) {
            if (next > 0 && dist[next] == UNREACHABLE) {
                dist[next] = dist[cell] + 1;
                queue.append(next);
            }
        }
    }
    return dist;
}

function individualCost(region, moves) {
    var best = {"0": 0};
    for (var robot in region.robots) {
        var dist = distancesFrom(moves, robot);
        var next = {};
        for (var mask in best) {
            for (var i = 1; i <= arrayLen(region.shelters); i++) {
                var bit = 2 ^ (i - 1);
                var d = dist[region.shelters[i]];
                if (bitAnd(mask, bit) != 0 || d == UNREACHABLE) continue;
                var key = bitOr(mask, bit);
                var total = best[mask] + d;
                if (!next.keyExists(key) || total < next[key]) next[key] = total;
            }
        }
        best = next;
    }
    return best.reduce((low, mask, cost) => min(low, cost), UNREACHABLE);
}

function broadcastCost(region, moves) {
    var shelterDist = region.shelters.map((shelter) => distancesFrom(moves, shelter));
    var isShelter = {};
    region.shelters.each((shelter) => { isShelter[shelter] = true; });
    var nearest = [];
    for (var cell = 1; cell <= arrayLen(moves); cell++) {
        nearest.append(shelterDist.reduce((low, dist) => min(low, dist[cell]), UNREACHABLE));
    }

    // Admissible bound: the farthest robot from any shelter, or the farthest
    // shelter from any robot.
    var heuristic = (state) => {
        var h = 0;
        for (var cell in state) h = max(h, nearest[cell]);
        for (var dist in shelterDist) {
            var closest = UNREACHABLE;
            for (var cell in state) closest = min(closest, dist[cell]);
            h = max(h, closest);
        }
        return h;
    };

    var start = duplicate(region.robots);
    arraySort(start, "numeric");
    var startKey = arrayToList(start);
    var best = {};
    best[startKey] = 0;
    var buckets = {};
    var startF = heuristic(start);
    buckets[startF] = [startKey];
    var f = startF;
    var pending = 1;

    while (pending > 0) {
        if (!buckets.keyExists(f)) buckets[f] = [];
        while (arrayLen(buckets[f]) > 0) {
            var key = buckets[f].pop();
            pending--;
            var g = best[key];
            var state = listToArray(key);
            if (state.every((cell) => isShelter.keyExists(cell))) return g;
            var occupied = {};
            state.each((cell) => { occupied[cell] = true; });
            for (var d = 1; d <= 4; d++) {
                var moved = [];
                for (var cell in state) {
                    var n = moves[cell][d];
                    moved.append(n > 0 && !occupied.keyExists(n) ? n : cell);
                }
                arraySort(moved, "numeric");
                var movedKey = arrayToList(moved);
                if (!best.keyExists(movedKey) || best[movedKey] > g + 1) {
                    best[movedKey] = g + 1;
                    var priority = g + 1 + heuristic(moved);
                    if (!buckets.keyExists(priority)) buckets[priority] = [];
                    buckets[priority].append(movedKey);
                    pending++;
                }
            }
        }
        buckets.delete(f);
        f++;
    }
    return -1;
}

input = fileRead(getDirectoryFromPath(getCurrentTemplatePath()) & "../input.txt").trim().replace(chr(13), "", "all");
total1 = 1;
total2 = 1;
for (block in input.split(chr(10) & chr(10))) {
    region = parseRegion(block.trim());
    moves = buildMoves(region);
    total1 *= individualCost(region, moves);
    total2 *= broadcastCost(region, moves);
}
writeOutput("Part 1: " & numberFormat(total1, "9") & chr(10));
writeOutput("Part 2: " & numberFormat(total2, "9") & chr(10));
</cfscript>
