const std = @import("std");

// Directions are bit positions; the opposite of d is d ^ 2.
const up = 0;
const right = 1;
const down = 2;
const left = 3;

// Every trace shape as a mask of the directions it connects.
const shape_glyphs = "|-F7LJ";
const shape_dirs = [6]u4{
    1 << up | 1 << down,
    1 << left | 1 << right,
    1 << down | 1 << right,
    1 << down | 1 << left,
    1 << up | 1 << right,
    1 << up | 1 << left,
};
const shape_cost = [6]u64{ 2, 3, 5, 7, 11, 13 };
const all_shapes: u6 = 0b111111;

const dr = [4]isize{ -1, 0, 1, 0 };
const dc = [4]isize{ 0, 1, 0, -1 };

/// For every set of candidate shapes: the directions some shape uses, and the
/// directions every shape uses.
const Tables = struct {
    any: [64]u4,
    all: [64]u4,
};

const tables: Tables = blk: {
    var t: Tables = .{ .any = undefined, .all = undefined };
    for (0..64) |set| {
        var any: u4 = 0;
        var all: u4 = 0b1111;
        for (shape_dirs, 0..) |dirs, s| {
            if (set >> s & 1 == 0) continue;
            any |= dirs;
            all &= dirs;
        }
        t.any[set] = any;
        t.all[set] = if (set == 0) 0 else all;
    }
    break :blk t;
};

const Board = struct {
    width: usize,
    height: usize,
    /// Candidate shapes per cell as a bitset; 0 for obstructions.
    cells: []u6,

    fn neighbor(b: Board, i: usize, d: usize) ?usize {
        const r = @as(isize, @intCast(i / b.width)) + dr[d];
        const c = @as(isize, @intCast(i % b.width)) + dc[d];
        if (r < 0 or c < 0 or r >= b.height or c >= b.width) return null;
        return @as(usize, @intCast(r)) * b.width + @as(usize, @intCast(c));
    }

    /// Candidate shapes of cell `i` that agree with what its neighbors still allow.
    fn revised(b: Board, i: usize) u6 {
        var keep: u6 = 0;
        shapes: for (shape_dirs, 0..) |dirs, s| {
            if (b.cells[i] >> @intCast(s) & 1 == 0) continue;
            for (0..4) |d| {
                const opposite: u2 = @intCast(d ^ 2);
                const n_set = if (b.neighbor(i, d)) |n| b.cells[n] else 0;
                const uses = dirs >> @intCast(d) & 1 == 1;
                const reachable = tables.any[n_set] >> opposite & 1 == 1;
                const forced = tables.all[n_set] >> opposite & 1 == 1;
                if (uses and !reachable) continue :shapes;
                if (!uses and forced) continue :shapes;
            }
            keep |= @as(u6, 1) << @intCast(s);
        }
        return keep;
    }
};

const Solver = struct {
    allocator: std.mem.Allocator,
    stack: []usize,
    queued: []bool,
    parent: []usize,

    fn init(allocator: std.mem.Allocator, n: usize) !Solver {
        return .{
            .allocator = allocator,
            .stack = try allocator.alloc(usize, n),
            .queued = try allocator.alloc(bool, n),
            .parent = try allocator.alloc(usize, n),
        };
    }

    fn deinit(s: Solver) void {
        s.allocator.free(s.stack);
        s.allocator.free(s.queued);
        s.allocator.free(s.parent);
    }

    /// Narrows candidate sets until stable, starting from the cells in `seeds`
    /// (or every cell when null). Returns false on contradiction.
    fn propagate(s: Solver, b: Board, seeds: ?[]const usize) bool {
        @memset(s.queued, false);
        var top: usize = 0;
        if (seeds) |list| {
            for (list) |i| {
                s.stack[top] = i;
                s.queued[i] = true;
                top += 1;
            }
        } else {
            for (0..b.cells.len) |i| {
                s.stack[top] = i;
                s.queued[i] = true;
                top += 1;
            }
        }
        while (top > 0) {
            top -= 1;
            const i = s.stack[top];
            s.queued[i] = false;
            const old = b.cells[i];
            if (old == 0) continue;
            const new = b.revised(i);
            if (new == old) continue;
            if (new == 0) return false;
            b.cells[i] = new;
            for (0..4) |d| {
                const n = b.neighbor(i, d) orelse continue;
                if (s.queued[n]) continue;
                s.stack[top] = n;
                s.queued[n] = true;
                top += 1;
            }
        }
        return true;
    }

    fn find(s: Solver, x: usize) usize {
        var root = x;
        while (s.parent[root] != root) root = s.parent[root];
        var cur = x;
        while (s.parent[cur] != root) {
            const next = s.parent[cur];
            s.parent[cur] = root;
            cur = next;
        }
        return root;
    }

    /// True when the settled cells contain no closed loop short of the full board.
    fn loopsAreValid(s: Solver, b: Board, trace_count: usize) bool {
        for (s.parent, 0..) |*p, i| p.* = i;
        for (b.cells, 0..) |set, i| {
            if (@popCount(set) != 1) continue;
            const dirs = shape_dirs[@ctz(set)];
            // Only look right and down so each edge is joined once.
            for ([_]usize{ right, down }) |d| {
                if (dirs >> @intCast(d) & 1 == 0) continue;
                const n = b.neighbor(i, d) orelse continue;
                const a = s.find(i);
                const c = s.find(n);
                if (a != c) {
                    s.parent[a] = c;
                    continue;
                }
                // Joining two cells already connected closes a loop.
                var size: usize = 0;
                for (0..b.cells.len) |k| {
                    if (@popCount(b.cells[k]) == 1 and s.find(k) == a) size += 1;
                }
                if (size != trace_count) return false;
            }
        }
        return true;
    }

    /// Depth-first search over the cells propagation could not settle.
    fn search(s: Solver, b: Board, trace_count: usize) !bool {
        if (!s.loopsAreValid(b, trace_count)) return false;

        var pick: ?usize = null;
        var pick_size: u3 = 7;
        for (b.cells, 0..) |set, i| {
            const size: u3 = @intCast(@popCount(set));
            if (size > 1 and size < pick_size) {
                pick = i;
                pick_size = size;
            }
        }
        const i = pick orelse return true;

        const saved = try s.allocator.dupe(u6, b.cells);
        defer s.allocator.free(saved);
        for (0..6) |shape| {
            const bit = @as(u6, 1) << @intCast(shape);
            if (saved[i] & bit == 0) continue;
            b.cells[i] = bit;
            var seeds: [4]usize = undefined;
            var count: usize = 0;
            for (0..4) |d| {
                seeds[count] = b.neighbor(i, d) orelse continue;
                count += 1;
            }
            if (s.propagate(b, seeds[0..count]) and try s.search(b, trace_count)) return true;
            @memcpy(b.cells, saved);
        }
        return false;
    }
};

fn parse(allocator: std.mem.Allocator, input: []const u8) !Board {
    var rows: std.ArrayList([]const u8) = .empty;
    defer rows.deinit(allocator);
    var lines = std.mem.tokenizeScalar(u8, input, '\n');
    while (lines.next()) |line| try rows.append(allocator, line);

    const width = rows.items[0].len;
    const cells = try allocator.alloc(u6, width * rows.items.len);
    for (rows.items, 0..) |row, r| {
        for (row, 0..) |ch, c| {
            cells[r * width + c] = switch (ch) {
                '#' => 0,
                '.' => all_shapes,
                else => @as(u6, 1) << @intCast(std.mem.indexOfScalar(u8, shape_glyphs, ch).?),
            };
        }
    }
    return .{ .width = width, .height = rows.items.len, .cells = cells };
}

/// Total print time of every cell whose shape is settled.
fn printTime(b: Board) u64 {
    var total: u64 = 0;
    for (b.cells, 0..) |set, i| {
        if (@popCount(set) != 1) continue;
        const factor = 1 + i / b.width + 1000 * (i % b.width);
        total += shape_cost[@ctz(set)] * factor;
    }
    return total;
}

pub fn main(init: std.process.Init) !void {
    const allocator = init.gpa;
    const io = init.io;

    const input = try std.Io.Dir.cwd().readFileAlloc(io, "../input.txt", allocator, .unlimited);
    defer allocator.free(input);

    const board = try parse(allocator, input);
    defer allocator.free(board.cells);

    const solver = try Solver.init(allocator, board.cells.len);
    defer solver.deinit();

    var trace_count: usize = 0;
    for (board.cells) |set| trace_count += @intFromBool(set != 0);

    if (!solver.propagate(board, null)) return error.Contradiction;
    const part1 = printTime(board);

    if (!try solver.search(board, trace_count)) return error.NoSolution;
    const part2 = printTime(board);

    std.debug.print("Part 1: {d}\n", .{part1});
    std.debug.print("Part 2: {d}\n", .{part2});
}
