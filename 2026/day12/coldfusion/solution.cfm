<cfscript>
// Day 12: Unfathomable Workshop
//
// A block is a recursively deployed room. Only a handful of its boundary doors
// can reach another boundary door, so each block is summarised by a small
// profile: its active doors and the shortest distances between them. A block
// one level up is composed from 19x19 sub-block profiles and solved with a
// shortest-path search over just those active doors.

inputPath = getDirectoryFromPath(getCurrentTemplatePath()) & "../input.txt";
lines = listToArray(fileRead(inputPath).trim(), chr(10));

INF = 1e18;
SIDES = ["L", "R", "T", "B"];
EXPANSIONS = 8;

// Struct keys are case-insensitive, so rooms are keyed by character code.
// Room "X": header, then n recursive rows, then n mundane rows.
function parseRooms(lines) {
    var roomCount = 0;
    for (var line in lines) {
        if (left(line, 5) == "Room ") roomCount++;
    }
    var n = (arrayLen(lines) / roomCount - 1) / 2;
    var rooms = {};
    for (var r = 0; r < roomCount; r++) {
        var start = r * (2 * n + 1) + 1;
        rooms[asc(mid(lines[start], 7, 1))] = {
            layout: arraySlice(lines, start + 1, n),
            walls: arraySlice(lines, start + 1 + n, n)
        };
    }
    return {rooms: rooms, n: n};
}

// Builds a profile from a door list and its distance matrix, dropping doors
// that cannot reach any other door.
function makeProfile(doors, d) {
    var keep = [];
    for (var a = 1; a <= arrayLen(doors); a++) {
        for (var b = 1; b <= arrayLen(doors); b++) {
            if (a != b && d[a][b] < INF) {
                arrayAppend(keep, a);
                break;
            }
        }
    }
    var profile = {doors: [], index: {}, d: []};
    for (var a in keep) {
        arrayAppend(profile.doors, doors[a]);
        profile.index[doors[a].side & ":" & doors[a].pos] = arrayLen(profile.doors);
        var row = [];
        for (var b in keep) arrayAppend(row, d[a][b]);
        arrayAppend(profile.d, row);
    }
    return profile;
}

// Profile of a single mundane room: breadth-first search between its four doors.
function roomProfile(walls, n) {
    var center = int(n / 2);
    var cells = {L: [center, 0], R: [center, n - 1], T: [0, center], B: [n - 1, center]};
    var doors = [];
    var d = [];
    for (var s in SIDES) arrayAppend(doors, {side: s, pos: 0});
    for (var from in SIDES) {
        var dist = {};
        var queue = [cells[from]];
        dist[cells[from][1] & "," & cells[from][2]] = 0;
        for (var head = 1; head <= arrayLen(queue); head++) {
            var cur = queue[head];
            var cd = dist[cur[1] & "," & cur[2]];
            for (var step in [[1, 0], [-1, 0], [0, 1], [0, -1]]) {
                var r = cur[1] + step[1];
                var c = cur[2] + step[2];
                if (r < 0 || c < 0 || r >= n || c >= n || mid(walls[r + 1], c + 1, 1) != ".") continue;
                if (structKeyExists(dist, r & "," & c)) continue;
                dist[r & "," & c] = cd + 1;
                arrayAppend(queue, [r, c]);
            }
        }
        var row = [];
        for (var to in SIDES) {
            var key = cells[to][1] & "," & cells[to][2];
            arrayAppend(row, structKeyExists(dist, key) ? dist[key] : INF);
        }
        arrayAppend(d, row);
    }
    return makeProfile(doors, d);
}

// Profile of a block whose n x n sub-blocks have the given profiles. width is
// the number of door positions along one side of a sub-block.
function composeProfile(layout, profiles, n, width) {
    var base = [];
    var total = 0;
    for (var i = 1; i <= n; i++) {
        for (var j = 1; j <= n; j++) {
            base[(i - 1) * n + j] = total;
            total += arrayLen(profiles[asc(mid(layout[i], j, 1))].doors);
        }
    }

    var adj = [];
    for (var id = 1; id <= total; id++) adj[id] = [];
    var boundary = [];
    for (var i = 1; i <= n; i++) {
        for (var j = 1; j <= n; j++) {
            var p = profiles[asc(mid(layout[i], j, 1))];
            var b0 = base[(i - 1) * n + j];
            for (var a = 1; a <= arrayLen(p.doors); a++) {
                var door = p.doors[a];
                var id = b0 + a;
                for (var b = 1; b <= arrayLen(p.doors); b++) {
                    if (a != b && p.d[a][b] < INF) arrayAppend(adj[id], [b0 + b, p.d[a][b]]);
                }
                // Doors on the outer edge become doors of the new block.
                var along = (door.side == "L" || door.side == "R" ? i - 1 : j - 1) * width + door.pos;
                if ((door.side == "L" && j == 1) || (door.side == "R" && j == n)
                    || (door.side == "T" && i == 1) || (door.side == "B" && i == n)) {
                    arrayAppend(boundary, {id: id, side: door.side, pos: along});
                    continue;
                }
                // Inner doors connect to the facing door of the neighbouring sub-block.
                var ni = i + (door.side == "B" ? 1 : door.side == "T" ? -1 : 0);
                var nj = j + (door.side == "R" ? 1 : door.side == "L" ? -1 : 0);
                var facing = {L: "R", R: "L", T: "B", B: "T"}[door.side] & ":" & door.pos;
                var np = profiles[asc(mid(layout[ni], nj, 1))];
                if (structKeyExists(np.index, facing)) {
                    arrayAppend(adj[id], [base[(ni - 1) * n + nj] + np.index[facing], 1]);
                }
            }
        }
    }

    var count = arrayLen(boundary);
    var d = [];
    for (var s = 1; s <= count; s++) {
        var dist = [];
        for (var id = 1; id <= total; id++) dist[id] = INF;
        dist[boundary[s].id] = 0;
        var queue = [boundary[s].id];
        for (var head = 1; head <= arrayLen(queue); head++) {
            var u = queue[head];
            for (var edge in adj[u]) {
                if (dist[u] + edge[2] < dist[edge[1]]) {
                    dist[edge[1]] = dist[u] + edge[2];
                    arrayAppend(queue, edge[1]);
                }
            }
        }
        var row = [];
        for (var t = 1; t <= count; t++) arrayAppend(row, dist[boundary[t].id]);
        arrayAppend(d, row);
    }
    return makeProfile(boundary, d);
}

function part1(lines) {
    var parsed = parseRooms(lines);
    var n = parsed.n;
    var profiles = {};
    for (var name in parsed.rooms) profiles[name] = roomProfile(parsed.rooms[name].walls, n);

    // The recursive map is the layout of T; every expansion adds one level.
    var width = 1;
    for (var level = 0; level <= EXPANSIONS; level++) {
        var next = {};
        for (var name in parsed.rooms) {
            next[name] = composeProfile(parsed.rooms[name].layout, profiles, n, width);
        }
        profiles = next;
        width *= n;
    }

    var top = profiles[asc("T")];
    var best = INF;
    for (var a = 1; a <= arrayLen(top.doors); a++) {
        for (var b = 1; b <= arrayLen(top.doors); b++) {
            if (top.doors[a].side == "L" && top.doors[b].side == "R") best = min(best, top.d[a][b]);
        }
    }
    return javacast("long", best);
}

// The final day's second star is claimed on the site; there is nothing to compute.
function part2() {
    return 0;
}

writeOutput("Part 1: " & part1(lines) & chr(10));
writeOutput("Part 2: " & part2() & chr(10));
</cfscript>
