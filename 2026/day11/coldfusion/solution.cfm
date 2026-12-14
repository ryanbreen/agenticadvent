<cfscript>
// Advent of Code 2026 day 11: Sprawling Warehouse
INF = 1e18;
pattern = "^acc = (?:acc \+ (-?\d+)|(-?\d+) - acc)(?: if acc ([<>]) (-?\d+))?$";

function group(text, m, i) {
    return m.pos[i + 1] > 0 ? mid(text, m.pos[i + 1], m.len[i + 1]) : "";
}

function parse(line) {
    var m = reFind(pattern, line, 1, true);
    var flip = group(line, m, 2) != "";
    return {
        flip: flip,
        x: val(flip ? group(line, m, 2) : group(line, m, 1)),
        cmp: group(line, m, 3),
        y: val(group(line, m, 4))
    };
}

function runs(ins, acc) {
    return ins.cmp == "" || (ins.cmp == "<" && acc < ins.y) || (ins.cmp == ">" && acc > ins.y);
}

// Intersect a list of [lo, hi] intervals with [lo, hi]
function clip(set, lo, hi) {
    var out = [];
    for (var iv in set) {
        var a = max(iv[1], lo);
        var b = min(iv[2], hi);
        if (a <= b) out.append([a, b]);
    }
    return out;
}

// Sort and merge overlapping or adjacent intervals
function normalize(set) {
    set.sort((p, q) => p[1] < q[1] ? -1 : (p[1] > q[1] ? 1 : 0));
    var out = [];
    for (var iv in set) {
        if (out.len() && iv[1] <= out.last()[2] + 1) {
            if (iv[2] > out.last()[2]) out.last()[2] = iv[2];
        } else {
            out.append([iv[1], iv[2]]);
        }
    }
    return out;
}

// Inputs that can produce any value in `set` through one instruction
function preimage(ins, set) {
    var kept = [];
    var ran = ins.flip
        ? set.map((iv) => [ins.x - iv[2], ins.x - iv[1]])
        : set.map((iv) => [iv[1] - ins.x, iv[2] - ins.x]);
    if (ins.cmp == "<") {
        kept = clip(set, ins.y, INF);
        ran = clip(ran, -INF, ins.y - 1);
    } else if (ins.cmp == ">") {
        kept = clip(set, -INF, ins.y);
        ran = clip(ran, ins.y + 1, INF);
    }
    kept.append(ran, true);
    return normalize(kept);
}

program = listToArray(fileRead(getDirectoryFromPath(getCurrentTemplatePath()) & "../input.txt").trim(), chr(10)).map((l) => parse(trim(l)));
target = 2026;

acc = target;
for (ins in program) {
    if (runs(ins, acc)) acc = ins.flip ? ins.x - acc : acc + ins.x;
}

set = [[target, target]];
for (i = program.len(); i >= 1; i--) set = preimage(program[i], set);
count = 0;
for (iv in set) count += iv[2] - iv[1] + 1;

writeOutput("Part 1: " & numberFormat(acc, "0") & chr(10));
writeOutput("Part 2: " & numberFormat(count, "0") & chr(10));
</cfscript>
