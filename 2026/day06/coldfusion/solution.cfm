<cfscript>
anchors = {1: [47, 30], 2: [29, 59], 3: [56, 35]};
target = 2026;

inputPath = getDirectoryFromPath(getCurrentTemplatePath()) & "../input.txt";
graph = {};

function link(a, b) {
    if (!graph.keyExists(a)) graph[a] = {};
    graph[a][b] = true;
}

for (line in listToArray(fileRead(inputPath).trim(), chr(10))) {
    node = listFirst(line, "-");
    for (other in listToArray(listLast(line, "-"))) {
        link(node, other);
        link(other, node);
    }
}

function distances(start) {
    var dist = {"#start#": 0};
    var queue = [start];
    var head = 1;
    while (head <= queue.len()) {
        var node = queue[head++];
        for (var next in graph[node]) {
            if (!dist.keyExists(next)) {
                dist[next] = dist[node] + 1;
                queue.append(next);
            }
        }
    }
    return dist;
}

n = int(sqr(graph.count()));
origin = "";
for (node in graph) {
    if (graph[node].count() == 2) {
        origin = node;
        break;
    }
}
fromOrigin = distances(origin);
adjacent = "";
for (node in graph) {
    if (graph[node].count() == 2 && fromOrigin[node] == n - 1) {
        adjacent = node;
        break;
    }
}
fromAdjacent = distances(adjacent);

coords = {};
for (node in graph) {
    coords[node] = [
        int((fromOrigin[node] - fromAdjacent[node] + n - 1) / 2),
        int((fromOrigin[node] + fromAdjacent[node] - n + 1) / 2)
    ];
}

function part1() {
    var mid = int(n / 2);
    for (var node in coords) {
        if (coords[node][1] == mid && coords[node][2] == mid) return node;
    }
}

function part2() {
    var last = n - 1;
    for (var swap in [false, true]) {
        for (var flipX in [false, true]) {
            for (var flipY in [false, true]) {
                var orient = (pos) => {
                    var x = swap ? pos[2] : pos[1];
                    var y = swap ? pos[1] : pos[2];
                    return [flipX ? last - x : x, flipY ? last - y : y];
                };
                var o = orient(coords[1]);
                var dx = anchors[1][1] - o[1];
                var dy = anchors[1][2] - o[2];
                var matches = true;
                for (var id in anchors) {
                    var p = orient(coords[id]);
                    if (p[1] + dx != anchors[id][1] || p[2] + dy != anchors[id][2]) {
                        matches = false;
                        break;
                    }
                }
                if (matches) {
                    var t = orient(coords[target]);
                    return (t[1] + dx) & "," & (t[2] + dy);
                }
            }
        }
    }
    throw(message = "no orientation matches the anchor lights");
}

writeOutput("Part 1: " & part1() & chr(10));
writeOutput("Part 2: " & part2() & chr(10));
</cfscript>
