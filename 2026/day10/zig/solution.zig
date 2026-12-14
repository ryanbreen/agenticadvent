const std = @import("std");
const Allocator = std.mem.Allocator;

const max_robots = 12;
const no_path = std.math.maxInt(u32);
const padding = std.math.maxInt(u16);

/// Robot positions of one connected area, sorted so equal states compare equal.
const State = [max_robots]u16;

const Region = struct {
    width: usize,
    /// True for every cell a robot may stand on.
    open: []bool,
    shelter: []bool,
    robots: []u16,

    /// Cell offset of one move; directions are up, right, down, left.
    fn delta(self: Region, d: usize) isize {
        const w: isize = @intCast(self.width);
        return switch (d) {
            0 => -w,
            1 => 1,
            2 => w,
            else => -1,
        };
    }
};

fn parseRegion(allocator: Allocator, text: []const u8) !Region {
    var rows = std.mem.tokenizeScalar(u8, text, '\n');
    const width = rows.peek().?.len;
    var open: std.ArrayList(bool) = .empty;
    var shelter: std.ArrayList(bool) = .empty;
    var robots: std.ArrayList(u16) = .empty;
    while (rows.next()) |row| {
        for (row) |c| {
            if (c == '@') try robots.append(allocator, @intCast(open.items.len));
            try open.append(allocator, c != '#');
            try shelter.append(allocator, c == 'S');
        }
    }
    return .{
        .width = width,
        .open = try open.toOwnedSlice(allocator),
        .shelter = try shelter.toOwnedSlice(allocator),
        .robots = try robots.toOwnedSlice(allocator),
    };
}

fn freeRegion(allocator: Allocator, region: Region) void {
    allocator.free(region.open);
    allocator.free(region.shelter);
    allocator.free(region.robots);
}

/// Walking distance from `from` to every cell, `no_path` where unreachable.
fn walkingDistances(allocator: Allocator, region: Region, from: u16) ![]u32 {
    const dist = try allocator.alloc(u32, region.open.len);
    @memset(dist, no_path);
    var queue: std.ArrayList(u16) = .empty;
    defer queue.deinit(allocator);
    dist[from] = 0;
    try queue.append(allocator, from);
    var head: usize = 0;
    while (head < queue.items.len) : (head += 1) {
        const cell = queue.items[head];
        for (0..4) |d| {
            const next: u16 = @intCast(@as(isize, cell) + region.delta(d));
            if (!region.open[next] or dist[next] != no_path) continue;
            dist[next] = dist[cell] + 1;
            try queue.append(allocator, next);
        }
    }
    return dist;
}

/// Fewest instructions when every robot is steered on its own: the cheapest
/// way to send each robot to a distinct shelter.
fn separateCost(allocator: Allocator, region: Region) !u64 {
    var shelters: std.ArrayList(u16) = .empty;
    defer shelters.deinit(allocator);
    for (region.shelter, 0..) |is_shelter, cell| {
        if (is_shelter) try shelters.append(allocator, @intCast(cell));
    }
    const n = shelters.items.len;
    const infinity = std.math.maxInt(u64);

    // best[mask]: cheapest way for the first popcount(mask) robots to fill `mask`.
    const best = try allocator.alloc(u64, @as(usize, 1) << @intCast(n));
    defer allocator.free(best);
    @memset(best, infinity);
    best[0] = 0;

    for (region.robots, 0..) |robot, i| {
        const dist = try walkingDistances(allocator, region, robot);
        defer allocator.free(dist);
        for (best, 0..) |base, mask| {
            if (base == infinity or @popCount(mask) != i) continue;
            for (shelters.items, 0..) |shelter, s| {
                const bit = @as(usize, 1) << @intCast(s);
                if (mask & bit != 0 or dist[shelter] == no_path) continue;
                best[mask | bit] = @min(best[mask | bit], base + dist[shelter]);
            }
        }
    }
    return best[best.len - 1];
}

/// Every arrangement the robots of one connected area can reach under
/// broadcast instructions, and how far each is from all robots sheltering.
const Area = struct {
    trans: [4][]u32,
    to_goal: []u32,

    fn deinit(self: Area, allocator: Allocator) void {
        for (self.trans) |t| allocator.free(t);
        allocator.free(self.to_goal);
    }
};

/// Applies one broadcast move: robots nearest the wall in that direction go
/// first, so a robot may step into the cell its neighbour just left.
fn broadcast(region: Region, occupied: []bool, from: []const u16, d: usize) State {
    for (from) |p| occupied[p] = true;
    const delta = region.delta(d);
    var to: State = @splat(padding);
    for (0..from.len) |k| {
        const i = if (d == 1 or d == 2) from.len - 1 - k else k;
        const target: u16 = @intCast(@as(isize, from[i]) + delta);
        to[i] = from[i];
        if (region.open[target] and !occupied[target]) {
            occupied[from[i]] = false;
            occupied[target] = true;
            to[i] = target;
        }
    }
    for (to[0..from.len]) |p| occupied[p] = false;
    std.mem.sortUnstable(u16, to[0..from.len], {}, std.sort.asc(u16));
    return to;
}

fn buildArea(allocator: Allocator, region: Region, robots: []const u16) !Area {
    const n = robots.len;
    const occupied = try allocator.alloc(bool, region.open.len);
    defer allocator.free(occupied);
    @memset(occupied, false);

    var states: std.ArrayList(State) = .empty;
    defer states.deinit(allocator);
    var ids = std.AutoHashMap(State, u32).init(allocator);
    defer ids.deinit();
    var trans: [4]std.ArrayList(u32) = @splat(.empty);
    errdefer for (&trans) |*t| t.deinit(allocator);

    var start: State = @splat(padding);
    @memcpy(start[0..n], robots);
    std.mem.sortUnstable(u16, start[0..n], {}, std.sort.asc(u16));
    try ids.put(start, 0);
    try states.append(allocator, start);

    var head: usize = 0;
    while (head < states.items.len) : (head += 1) {
        for (0..4) |d| {
            const next = broadcast(region, occupied, states.items[head][0..n], d);
            const entry = try ids.getOrPut(next);
            if (!entry.found_existing) {
                entry.value_ptr.* = @intCast(states.items.len);
                try states.append(allocator, next);
            }
            try trans[d].append(allocator, entry.value_ptr.*);
        }
    }

    const count = states.items.len;
    var area: Area = undefined;
    for (0..4) |d| area.trans[d] = try trans[d].toOwnedSlice(allocator);
    errdefer for (area.trans) |t| allocator.free(t);

    // Walk the moves backwards from every all-sheltered arrangement.
    const first_in = try allocator.alloc(u32, count + 1);
    defer allocator.free(first_in);
    @memset(first_in, 0);
    for (area.trans) |t| for (t) |to| {
        first_in[to + 1] += 1;
    };
    for (0..count) |s| first_in[s + 1] += first_in[s];
    const sources = try allocator.alloc(u32, first_in[count]);
    defer allocator.free(sources);
    const fill = try allocator.dupe(u32, first_in[0..count]);
    defer allocator.free(fill);
    for (area.trans) |t| for (t, 0..) |to, from| {
        sources[fill[to]] = @intCast(from);
        fill[to] += 1;
    };

    area.to_goal = try allocator.alloc(u32, count);
    errdefer allocator.free(area.to_goal);
    @memset(area.to_goal, no_path);
    var queue: std.ArrayList(u32) = .empty;
    defer queue.deinit(allocator);
    for (states.items, 0..) |state, s| {
        const sheltered = for (state[0..n]) |p| {
            if (!region.shelter[p]) break false;
        } else true;
        if (!sheltered) continue;
        area.to_goal[s] = 0;
        try queue.append(allocator, @intCast(s));
    }
    head = 0;
    while (head < queue.items.len) : (head += 1) {
        const s = queue.items[head];
        for (sources[first_in[s]..first_in[s + 1]]) |from| {
            if (area.to_goal[from] != no_path) continue;
            area.to_goal[from] = area.to_goal[s] + 1;
            try queue.append(allocator, from);
        }
    }
    return area;
}

/// Splits the region's robots by the connected area they can walk in.
fn robotsByArea(allocator: Allocator, region: Region) ![][]u16 {
    const label = try allocator.alloc(u16, region.open.len);
    defer allocator.free(label);
    @memset(label, padding);

    var groups: std.ArrayList([]u16) = .empty;
    errdefer groups.deinit(allocator);
    for (region.robots) |robot| {
        if (label[robot] != padding) continue;
        const dist = try walkingDistances(allocator, region, robot);
        defer allocator.free(dist);
        var members: std.ArrayList(u16) = .empty;
        defer members.deinit(allocator);
        for (dist, 0..) |d, cell| if (d != no_path) {
            label[cell] = robot;
        };
        for (region.robots) |other| {
            if (label[other] == robot) try members.append(allocator, other);
        }
        try groups.append(allocator, try members.toOwnedSlice(allocator));
    }
    return groups.toOwnedSlice(allocator);
}

/// Fewest broadcast instructions that leave every robot sheltered. The areas
/// move in lockstep, so the search runs over their combined arrangements with
/// A*; the slowest area's remaining distance never overestimates.
fn broadcastCost(allocator: Allocator, region: Region) !u64 {
    const groups = try robotsByArea(allocator, region);
    defer {
        for (groups) |g| allocator.free(g);
        allocator.free(groups);
    }
    const areas = try allocator.alloc(Area, groups.len);
    defer allocator.free(areas);
    const radix = try allocator.alloc(u64, groups.len);
    defer allocator.free(radix);
    var built: usize = 0;
    defer for (areas[0..built]) |a| a.deinit(allocator);

    var stride: u64 = 1;
    for (groups, 0..) |robots, g| {
        areas[g] = try buildArea(allocator, region, robots);
        built += 1;
        radix[g] = stride;
        stride = try std.math.mul(u64, stride, areas[g].to_goal.len);
    }

    const Search = struct {
        areas: []const Area,
        radix: []const u64,

        fn part(self: @This(), code: u64, g: usize) u32 {
            return @intCast(code / self.radix[g] % self.areas[g].to_goal.len);
        }

        fn remaining(self: @This(), code: u64) u32 {
            var worst: u32 = 0;
            for (0..self.areas.len) |g| {
                worst = @max(worst, self.areas[g].to_goal[self.part(code, g)]);
            }
            return worst;
        }

        fn move(self: @This(), code: u64, d: usize) u64 {
            var next: u64 = 0;
            for (0..self.areas.len) |g| {
                next += self.areas[g].trans[d][self.part(code, g)] * self.radix[g];
            }
            return next;
        }
    };
    const search: Search = .{ .areas = areas, .radix = radix };

    var cost = std.AutoHashMap(u64, u32).init(allocator);
    defer cost.deinit();
    var buckets: std.ArrayList(std.ArrayList(u64)) = .empty;
    defer {
        for (buckets.items) |*b| b.deinit(allocator);
        buckets.deinit(allocator);
    }

    const lower = search.remaining(0);
    if (lower == no_path) return error.Unsolvable;
    try cost.put(0, 0);
    // Buckets are indexed by f = steps so far + remaining distance.
    var f: u32 = lower;
    try buckets.appendNTimes(allocator, .empty, f + 1);
    try buckets.items[f].append(allocator, 0);

    while (f < buckets.items.len) : (f += 1) {
        var i: usize = 0;
        while (i < buckets.items[f].items.len) : (i += 1) {
            const code = buckets.items[f].items[i];
            const h = search.remaining(code);
            const steps = cost.get(code).?;
            if (steps + h != f) continue;
            if (h == 0) return steps;
            for (0..4) |d| {
                const next = search.move(code, d);
                const next_h = search.remaining(next);
                if (next_h == no_path) continue;
                const entry = try cost.getOrPut(next);
                if (entry.found_existing and entry.value_ptr.* <= steps + 1) continue;
                entry.value_ptr.* = steps + 1;
                const next_f = steps + 1 + next_h;
                while (buckets.items.len <= next_f) try buckets.append(allocator, .empty);
                try buckets.items[next_f].append(allocator, next);
            }
        }
    }
    return error.Unsolvable;
}

pub fn main(init: std.process.Init) !void {
    const allocator = init.gpa;
    const io = init.io;

    const input = try std.Io.Dir.cwd().readFileAlloc(io, "../input.txt", allocator, .unlimited);
    defer allocator.free(input);

    var part1: u64 = 1;
    var part2: u64 = 1;
    var regions = std.mem.splitSequence(u8, std.mem.trim(u8, input, "\n"), "\n\n");
    while (regions.next()) |text| {
        const region = try parseRegion(allocator, text);
        defer freeRegion(allocator, region);
        part1 *= try separateCost(allocator, region);
        part2 *= try broadcastCost(allocator, region);
    }

    std.debug.print("Part 1: {d}\n", .{part1});
    std.debug.print("Part 2: {d}\n", .{part2});
}
