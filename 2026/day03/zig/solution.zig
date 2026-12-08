const std = @import("std");

const Grid = struct {
    trees: []const bool,
    size: i32,

    fn has(self: Grid, x: i32, y: i32) bool {
        if (x < 0 or y < 0 or x >= self.size or y >= self.size) return false;
        return self.trees[@intCast(y * self.size + x)];
    }
};

/// Counts squares. Each square has exactly one edge vector (dx, dy) with dx > 0 and
/// dy >= 0, so enumerating those from every tree counts each square once.
fn countSquares(grid: Grid, rotated: bool) u64 {
    const max_dy: i32 = if (rotated) grid.size else 1;
    var total: u64 = 0;
    var y: i32 = 0;
    while (y < grid.size) : (y += 1) {
        var x: i32 = 0;
        while (x < grid.size) : (x += 1) {
            if (!grid.has(x, y)) continue;
            var dx: i32 = 1;
            while (dx < grid.size) : (dx += 1) {
                var dy: i32 = 0;
                while (dy < max_dy) : (dy += 1) {
                    if (grid.has(x + dx, y + dy) and
                        grid.has(x - dy, y + dx) and
                        grid.has(x + dx - dy, y + dy + dx))
                    {
                        total += 1;
                    }
                }
            }
        }
    }
    return total;
}

pub fn main(init: std.process.Init) !void {
    const arena = init.arena.allocator();
    const data = try std.Io.Dir.cwd().readFileAlloc(init.io, "../input.txt", arena, .unlimited);
    const text = std.mem.trim(u8, data, &std.ascii.whitespace);

    const size: i32 = @intCast(std.mem.indexOfScalar(u8, text, '\n') orelse text.len);
    const trees = try arena.alloc(bool, @intCast(size * size));
    var rows = std.mem.tokenizeScalar(u8, text, '\n');
    var i: usize = 0;
    while (rows.next()) |row| {
        for (row) |c| {
            trees[i] = c == '#';
            i += 1;
        }
    }
    const grid: Grid = .{ .trees = trees, .size = size };

    std.debug.print("Part 1: {d}\n", .{countSquares(grid, false)});
    std.debug.print("Part 2: {d}\n", .{countSquares(grid, true)});
}
