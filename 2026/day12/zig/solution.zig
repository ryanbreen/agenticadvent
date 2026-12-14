const std = @import("std");

// Every room map is 19x19 and every mundane room has exactly one doorway per
// side, in the middle. A block of rooms therefore also exposes (at most) one
// usable door per side, in the middle, so any block, however many expansions
// deep, is summarised by a 4x4 matrix of shortest distances between its doors.
const size = 19;
const mid = size / 2;
const expansions = 9; // the initial map plus eight recursive expansions
const inf = std.math.maxInt(u64) / 4;

const Side = enum(u2) { north, south, west, east };
const Matrix = [4][4]u64;

const Room = struct {
    recursive: [size][size]u8,
    mundane: [size][size]u8,
};

const Workshop = struct {
    rooms: [256]Room,
    names: std.ArrayList(u8),
};

fn parse(gpa: std.mem.Allocator, text: []const u8) !Workshop {
    var workshop: Workshop = .{ .rooms = undefined, .names = .empty };
    errdefer workshop.names.deinit(gpa);

    var lines = std.mem.tokenizeAny(u8, text, "\r\n");
    while (lines.next()) |header| {
        // Room "X":
        const name = header[6];
        const room = &workshop.rooms[name];
        for (&room.recursive) |*row| row.* = lines.next().?[0..size].*;
        for (&room.mundane) |*row| row.* = lines.next().?[0..size].*;
        try workshop.names.append(gpa, name);
    }
    return workshop;
}

/// Shortest distances between the four doors of a single mundane room.
fn roomMatrix(mundane: *const [size][size]u8) Matrix {
    const doors = [4][2]u8{ .{ 0, mid }, .{ size - 1, mid }, .{ mid, 0 }, .{ mid, size - 1 } };
    var matrix: Matrix = undefined;
    for (doors, 0..) |from, a| {
        var dist: [size][size]u64 = @splat(@splat(inf));
        var queue: [size * size][2]u8 = undefined;
        var head: usize = 0;
        var tail: usize = 0;
        dist[from[0]][from[1]] = 0;
        queue[tail] = from;
        tail += 1;
        while (head < tail) : (head += 1) {
            const r, const c = queue[head];
            const steps = [_][2]i8{ .{ -1, 0 }, .{ 1, 0 }, .{ 0, -1 }, .{ 0, 1 } };
            for (steps) |step| {
                const nr = @as(i16, r) + step[0];
                const nc = @as(i16, c) + step[1];
                if (nr < 0 or nc < 0 or nr >= size or nc >= size) continue;
                const rr: u8 = @intCast(nr);
                const cc: u8 = @intCast(nc);
                if (mundane[rr][cc] != '.' or dist[rr][cc] != inf) continue;
                dist[rr][cc] = dist[r][c] + 1;
                queue[tail] = .{ rr, cc };
                tail += 1;
            }
        }
        for (doors, 0..) |to, b| matrix[a][b] = dist[to[0]][to[1]];
    }
    return matrix;
}

const Item = struct { dist: u64, node: u32 };

fn byDistance(_: void, a: Item, b: Item) std.math.Order {
    return std.math.order(a.dist, b.dist);
}

/// Matrix of a block whose 19x19 children have the given matrices: Dijkstra
/// over (child, door) nodes, where doors of adjacent children touch at cost 1.
fn expand(
    gpa: std.mem.Allocator,
    recursive: *const [size][size]u8,
    children: *const [256]Matrix,
) !Matrix {
    const node_count = size * size * 4;
    var dist: [node_count]u64 = undefined;
    var queue: std.PriorityQueue(Item, void, byDistance) = .empty;
    defer queue.deinit(gpa);

    const entries = [4]u32{
        node(0, mid, .north),
        node(size - 1, mid, .south),
        node(mid, 0, .west),
        node(mid, size - 1, .east),
    };

    var result: Matrix = undefined;
    for (entries, 0..) |source, a| {
        @memset(&dist, inf);
        dist[source] = 0;
        try queue.push(gpa, .{ .dist = 0, .node = source });
        while (queue.pop()) |item| {
            if (item.dist > dist[item.node]) continue;
            const cell = item.node / 4;
            const r = cell / size;
            const c = cell % size;
            const side: usize = item.node % 4;

            // Cross the child from this door to its other doors.
            const row = children[recursive[r][c]][side];
            for (row, 0..) |cost, other| {
                if (cost < inf) try relax(gpa, &queue, &dist, item.dist + cost, cell * 4 + @as(u32, @intCast(other)));
            }
            // Step through this door into the neighbouring child.
            switch (@as(Side, @enumFromInt(side))) {
                .north => if (r > 0) try relax(gpa, &queue, &dist, item.dist + 1, node(r - 1, c, .south)),
                .south => if (r < size - 1) try relax(gpa, &queue, &dist, item.dist + 1, node(r + 1, c, .north)),
                .west => if (c > 0) try relax(gpa, &queue, &dist, item.dist + 1, node(r, c - 1, .east)),
                .east => if (c < size - 1) try relax(gpa, &queue, &dist, item.dist + 1, node(r, c + 1, .west)),
            }
        }
        for (entries, 0..) |target, b| result[a][b] = dist[target];
    }
    return result;
}

fn node(r: usize, c: usize, side: Side) u32 {
    return @intCast((r * size + c) * 4 + @intFromEnum(side));
}

fn relax(
    gpa: std.mem.Allocator,
    queue: *std.PriorityQueue(Item, void, byDistance),
    dist: []u64,
    candidate: u64,
    target: u32,
) !void {
    if (candidate >= dist[target]) return;
    dist[target] = candidate;
    try queue.push(gpa, .{ .dist = candidate, .node = target });
}

fn part1(gpa: std.mem.Allocator, input: []const u8) !u64 {
    var workshop = try parse(gpa, input);
    defer workshop.names.deinit(gpa);

    var current: [256]Matrix = undefined;
    for (workshop.names.items) |name| current[name] = roomMatrix(&workshop.rooms[name].mundane);

    for (0..expansions) |_| {
        var next: [256]Matrix = undefined;
        for (workshop.names.items) |name| {
            next[name] = try expand(gpa, &workshop.rooms[name].recursive, &current);
        }
        current = next;
    }
    return current['T'][@intFromEnum(Side.west)][@intFromEnum(Side.east)];
}

fn part2() u64 {
    // The final day's second star is free: there is nothing to compute.
    return 0;
}

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;
    const io = init.io;

    const input = try std.Io.Dir.cwd().readFileAlloc(io, "../input.txt", gpa, .limited(1 << 20));
    defer gpa.free(input);

    var buffer: [128]u8 = undefined;
    var stdout = std.Io.File.stdout().writer(io, &buffer);
    try stdout.interface.print("Part 1: {d}\n", .{try part1(gpa, input)});
    try stdout.interface.print("Part 2: {d}\n", .{part2()});
    try stdout.interface.flush();
}
