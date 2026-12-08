const std = @import("std");

const Point = struct { x: i32, y: i32 };

const Grid = struct {
    n: i32,
    pos: []Point,
};

const Graph = struct {
    adj: []const []const u32,

    fn bfs(g: Graph, allocator: std.mem.Allocator, start: u32) ![]i32 {
        const dist = try allocator.alloc(i32, g.adj.len);
        @memset(dist, -1);
        var queue: std.ArrayList(u32) = .empty;
        try queue.append(allocator, start);
        dist[start] = 0;
        var head: usize = 0;
        while (head < queue.items.len) : (head += 1) {
            const node = queue.items[head];
            for (g.adj[node]) |next| {
                if (dist[next] >= 0) continue;
                dist[next] = dist[node] + 1;
                try queue.append(allocator, next);
            }
        }
        return dist;
    }
};

fn parseGraph(allocator: std.mem.Allocator, data: []const u8) !Graph {
    var lists: std.ArrayList(std.ArrayList(u32)) = .empty;
    var lines = std.mem.tokenizeScalar(u8, data, '\n');
    while (lines.next()) |line| {
        const dash = std.mem.indexOfScalar(u8, line, '-') orelse return error.BadLine;
        const from = try std.fmt.parseInt(u32, line[0..dash], 10);
        var targets = std.mem.splitScalar(u8, std.mem.trim(u8, line[dash + 1 ..], &std.ascii.whitespace), ',');
        while (targets.next()) |text| {
            const to = try std.fmt.parseInt(u32, text, 10);
            const top = @max(from, to);
            while (lists.items.len <= top) try lists.append(allocator, .empty);
            try lists.items[from].append(allocator, to);
            try lists.items[to].append(allocator, from);
        }
    }

    const adj = try allocator.alloc([]const u32, lists.items.len);
    for (lists.items, adj) |*list, *out| {
        std.mem.sort(u32, list.items, {}, std.sort.asc(u32));
        var unique: usize = 0;
        for (list.items) |id| {
            if (unique == 0 or list.items[unique - 1] != id) {
                list.items[unique] = id;
                unique += 1;
            }
        }
        out.* = list.items[0..unique];
    }
    return .{ .adj = adj };
}

fn argMax(dist: []const i32) u32 {
    var best: u32 = 0;
    for (dist, 0..) |d, id| {
        if (d > dist[best]) best = @intCast(id);
    }
    return best;
}

/// Lay the square grid out on integer coordinates, using two adjacent corners as the axes.
fn layout(allocator: std.mem.Allocator, graph: Graph) !Grid {
    var corner: u32 = 0;
    for (graph.adj, 0..) |neighbors, id| {
        if (neighbors.len == 2) {
            corner = @intCast(id);
            break;
        }
    }
    const from_a = try graph.bfs(allocator, corner);
    const side = @divExact(from_a[argMax(from_a)], 2) + 1;

    var adjacent: u32 = 0;
    for (graph.adj, 0..) |neighbors, id| {
        if (neighbors.len == 2 and from_a[id] == side - 1) {
            adjacent = @intCast(id);
            break;
        }
    }
    const from_b = try graph.bfs(allocator, adjacent);

    const pos = try allocator.alloc(Point, graph.adj.len);
    for (pos, from_a, from_b) |*p, da, db| {
        if (da < 0) continue;
        const y = @divExact(da + db - (side - 1), 2);
        p.* = .{ .x = da - y, .y = y };
    }
    return .{ .n = side, .pos = pos };
}

fn part1(grid: Grid) u32 {
    const mid = @divExact(grid.n - 1, 2);
    for (grid.pos, 0..) |p, id| {
        if (p.x == mid and p.y == mid) return @intCast(id);
    }
    unreachable;
}

fn orient(p: Point, symmetry: u3, n: i32) Point {
    const swapped: Point = if (symmetry & 1 != 0) .{ .x = p.y, .y = p.x } else p;
    return .{
        .x = if (symmetry & 2 != 0) n - 1 - swapped.x else swapped.x,
        .y = if (symmetry & 4 != 0) n - 1 - swapped.y else swapped.y,
    };
}

fn part2(grid: Grid, anchors: [3]Point, query: u32) !Point {
    for (0..8) |s| {
        const symmetry: u3 = @intCast(s);
        const first = orient(grid.pos[1], symmetry, grid.n);
        const dx = anchors[0].x - first.x;
        const dy = anchors[0].y - first.y;
        var ok = true;
        for (anchors, 1..) |want, id| {
            const got = orient(grid.pos[id], symmetry, grid.n);
            ok = ok and got.x + dx == want.x and got.y + dy == want.y;
        }
        if (ok) {
            const p = orient(grid.pos[query], symmetry, grid.n);
            return .{ .x = p.x + dx, .y = p.y + dy };
        }
    }
    return error.NoOrientation;
}

pub fn main(init: std.process.Init) !void {
    const allocator = init.arena.allocator();
    const data = try std.Io.Dir.cwd().readFileAlloc(init.io, "../input.txt", allocator, .unlimited);

    const graph = try parseGraph(allocator, data);
    const grid = try layout(allocator, graph);

    const anchors = [3]Point{ .{ .x = 47, .y = 30 }, .{ .x = 29, .y = 59 }, .{ .x = 56, .y = 35 } };
    const light = try part2(grid, anchors, 2026);

    std.debug.print("Part 1: {d}\n", .{part1(grid)});
    std.debug.print("Part 2: {d},{d}\n", .{ light.x, light.y });
}
