<cfscript>
// Each open tile has four edges (up/right/down/left) that are on or off. Every
// tile needs exactly two edges on and the finished board must be a single loop.
// Propagation fixes forced edges; depth-first search covers the rest.
// Edge state lives at slot (tile - 1) * 4 + direction + 1; tiles are 1-based.

UP = 0; RIGHT = 1; DOWN = 2; LEFT = 3;
UNKNOWN = -1; OFF = 0; ON = 1;
shapeEdges = {
    "|": [UP, DOWN], "-": [LEFT, RIGHT], "F": [DOWN, RIGHT],
    "7": [DOWN, LEFT], "L": [UP, RIGHT], "J": [UP, LEFT]
};
cost = {"|": 2, "-": 3, "F": 5, "7": 7, "L": 11, "J": 13};
// Maps the bitmask of ON directions to the cost of the shape they form.
costByMask = {};
for (shape in shapeEdges) {
    costByMask[(2 ^ shapeEdges[shape][1]) + (2 ^ shapeEdges[shape][2])] = cost[shape];
}

rows = listToArray(fileRead(getDirectoryFromPath(getCurrentTemplatePath()) & "../input.txt").trim(), chr(10));
height = arrayLen(rows);
width = len(rows[1]);
size = height * width;
cells = rows.reduce((all, row) => all & row, "");

isOpen = [];
neighbor = [];
state = [];
farEnd = [];
onCount = [];
unknownCount = [];
tiles = 0;
for (i = 1; i <= size; i++) {
    isOpen[i] = mid(cells, i, 1) != "##";
    farEnd[i] = i;
    onCount[i] = 0;
    unknownCount[i] = 0;
    if (isOpen[i]) tiles++;
}
steps = [-width, 1, width, -1];
for (i = 1; i <= size; i++) {
    r = int((i - 1) / width);
    c = (i - 1) % width;
    for (d = 0; d < 4; d++) {
        j = 0;
        inside = (d == UP && r > 0) || (d == DOWN && r < height - 1)
            || (d == LEFT && c > 0) || (d == RIGHT && c < width - 1);
        if (isOpen[i] && inside && isOpen[i + steps[d + 1]]) j = i + steps[d + 1];
        neighbor[(i - 1) * 4 + d + 1] = j;
        state[(i - 1) * 4 + d + 1] = j > 0 ? UNKNOWN : OFF;
        if (j > 0) unknownCount[i]++;
    }
}
edgesOn = 0;
trail = [];
pending = [];

function slotOf(i, d) {
    return (i - 1) * 4 + d + 1;
}

// Joins the paths ending at u and v; false if that closes a loop too early.
function joinPaths(u, v) {
    var a = farEnd[u];
    var b = farEnd[v];
    var closing = a == v;
    edgesOn++;
    trail.append([1, a, b, farEnd[a], farEnd[b], closing]);
    if (closing) return edgesOn == tiles;
    farEnd[a] = b;
    farEnd[b] = a;
    return true;
}

// Sets an edge on both of its tiles; false on contradiction.
function setEdge(i, d, value) {
    var current = state[slotOf(i, d)];
    if (current == value) return true;
    if (current != UNKNOWN) return false;
    var j = neighbor[slotOf(i, d)];
    state[slotOf(i, d)] = value;
    state[slotOf(j, (d + 2) % 4)] = value;
    unknownCount[i]--;
    unknownCount[j]--;
    if (value == ON) {
        onCount[i]++;
        onCount[j]++;
    }
    trail.append([0, i, d, j, value]);
    pending.append(i);
    pending.append(j);
    return value == OFF || joinPaths(i, j);
}

function undoTo(mark) {
    pending.clear();
    while (trail.len() > mark) {
        var entry = trail.last();
        trail.deleteAt(trail.len());
        if (entry[1] == 0) {
            state[slotOf(entry[2], entry[3])] = UNKNOWN;
            state[slotOf(entry[4], (entry[3] + 2) % 4)] = UNKNOWN;
            unknownCount[entry[2]]++;
            unknownCount[entry[4]]++;
            if (entry[5] == ON) {
                onCount[entry[2]]--;
                onCount[entry[4]]--;
            }
        } else {
            edgesOn--;
            if (!entry[6]) {
                farEnd[entry[2]] = entry[4];
                farEnd[entry[3]] = entry[5];
            }
        }
    }
}

function propagate() {
    while (pending.len()) {
        var i = pending.last();
        pending.deleteAt(pending.len());
        var known = onCount[i];
        var undecided = unknownCount[i];
        if (known > 2 || known + undecided < 2) return false;
        if (undecided && (known == 2 || known + undecided == 2)) {
            var value = known == 2 ? OFF : ON;
            for (var d = 0; d < 4; d++) {
                if (state[slotOf(i, d)] == UNKNOWN && !setEdge(i, d, value)) return false;
            }
        }
    }
    return true;
}

function seed() {
    for (var i = 1; i <= size; i++) {
        if (!isOpen[i]) continue;
        var shape = mid(cells, i, 1);
        if (shapeEdges.keyExists(shape)) {
            for (var d = 0; d < 4; d++) {
                setEdge(i, d, shapeEdges[shape].find(d) ? ON : OFF);
            }
        }
        pending.append(i);
    }
    return propagate();
}

function total() {
    var sum = 0;
    for (var i = 1; i <= size; i++) {
        if (!isOpen[i] || onCount[i] != 2) continue;
        var mask = 0;
        for (var d = 0; d < 4; d++) {
            if (state[slotOf(i, d)] == ON) mask += 2 ^ d;
        }
        sum += costByMask[mask] * (1 + int((i - 1) / width) + 1000 * ((i - 1) % width));
    }
    return sum;
}

// Depth-first search; returns the loop's print time, or -1 if there is none.
function solve() {
    var best = 0;
    var bestOpen = 5;
    var bestOn = 0;
    for (var i = 1; i <= size; i++) {
        if (!isOpen[i]) continue;
        var open = unknownCount[i];
        if (!open) continue;
        if (open < bestOpen || (open == bestOpen && onCount[i] > bestOn)) {
            best = i; bestOpen = open; bestOn = onCount[i];
        }
    }
    if (!best) return edgesOn == tiles ? total() : -1;

    var d = 0;
    while (state[slotOf(best, d)] != UNKNOWN) d++;
    for (var value in [ON, OFF]) {
        var mark = trail.len();
        var result = -1;
        if (setEdge(best, d, value) && propagate()) result = solve();
        undoTo(mark);
        if (result != -1) return result;
    }
    return -1;
}

seed();
writeOutput("Part 1: " & total() & chr(10));
writeOutput("Part 2: " & solve() & chr(10));
</cfscript>
