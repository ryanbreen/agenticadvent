const std = @import("std");

const eps = 1e-9;

/// The instructions form a linear system: one row per instruction, one column
/// per location, plus two trailing columns for the x and y right-hand sides.
const System = struct {
    allocator: std.mem.Allocator,
    columns: std.StringHashMap(usize),
    rows: std.ArrayList([]f64) = .empty,

    fn init(allocator: std.mem.Allocator) System {
        return .{ .allocator = allocator, .columns = .init(allocator) };
    }

    fn deinit(self: *System) void {
        for (self.rows.items) |row| self.allocator.free(row);
        self.rows.deinit(self.allocator);
        self.columns.deinit();
    }

    fn column(self: *System, name: []const u8) !usize {
        const entry = try self.columns.getOrPut(name);
        if (!entry.found_existing) entry.value_ptr.* = self.columns.count() - 1;
        return entry.value_ptr.*;
    }
};

const Term = struct { name: []const u8, coef: f64 };

const Equation = struct {
    terms: [3]Term,
    len: usize,
    rhs: [2]f64,
};

pub fn main(init: std.process.Init) !void {
    const allocator = init.gpa;
    const io = init.io;

    const buffer = try std.Io.Dir.cwd().readFileAlloc(io, "../input.txt", allocator, .limited(1 << 24));
    defer allocator.free(buffer);

    var equations: std.ArrayList(Equation) = .empty;
    defer equations.deinit(allocator);
    try parse(allocator, buffer, &equations);

    var system = System.init(allocator);
    defer system.deinit();
    for (equations.items) |eq| {
        for (eq.terms[0..eq.len]) |term| _ = try system.column(term.name);
    }

    const width = system.columns.count() + 2;
    for (equations.items) |eq| {
        const row = try allocator.alloc(f64, width);
        @memset(row, 0);
        for (eq.terms[0..eq.len]) |term| row[system.columns.get(term.name).?] += term.coef;
        row[width - 2] = eq.rhs[0];
        row[width - 1] = eq.rhs[1];
        try system.rows.append(allocator, row);
    }

    eliminate(&system, width);

    const shovel = try lookup(&system, width, "SHOVEL");
    const x = try lookup(&system, width, "X");
    std.debug.print("Part 1: {d},{d}\n", .{ shovel[0], shovel[1] });
    std.debug.print("Part 2: {d},{d}\n", .{ x[0], x[1] });
}

fn parse(allocator: std.mem.Allocator, input: []const u8, equations: *std.ArrayList(Equation)) !void {
    var lines = std.mem.tokenizeScalar(u8, input, '\n');
    while (lines.next()) |line| {
        var words = std.mem.tokenizeScalar(u8, line, ' ');
        const name = words.next() orelse continue;
        _ = words.next(); // "is"
        const kind = words.next().?;
        var eq: Equation = undefined;
        if (std.mem.eql(u8, kind, "at")) {
            eq = .{
                .terms = .{ .{ .name = name, .coef = 1 }, undefined, undefined },
                .len = 1,
                .rhs = try parsePoint(words.next().?),
            };
        } else if (std.mem.eql(u8, kind, "between")) {
            const a = words.next().?;
            _ = words.next(); // "and"
            eq = .{
                .terms = .{ .{ .name = name, .coef = 2 }, .{ .name = a, .coef = -1 }, .{ .name = words.next().?, .coef = -1 } },
                .len = 3,
                .rhs = .{ 0, 0 },
            };
        } else {
            const delta = try parsePoint(kind);
            _ = words.next(); // "from"
            eq = .{
                .terms = .{ .{ .name = name, .coef = 1 }, .{ .name = words.next().?, .coef = -1 }, undefined },
                .len = 2,
                .rhs = delta,
            };
        }
        try equations.append(allocator, eq);
    }
}

fn parsePoint(text: []const u8) ![2]f64 {
    const comma = std.mem.indexOfScalar(u8, text, ',') orelse return error.InvalidPoint;
    return .{
        try std.fmt.parseFloat(f64, text[0..comma]),
        try std.fmt.parseFloat(f64, text[comma + 1 ..]),
    };
}

/// Gauss-Jordan elimination with partial pivoting, skipping rows that already
/// have a zero in the pivot column so the sparse system stays cheap.
fn eliminate(system: *System, width: usize) void {
    const rows = system.rows.items;
    var pivot_row: usize = 0;
    for (0..width - 2) |col| {
        if (pivot_row == rows.len) break;
        var best = pivot_row;
        for (pivot_row + 1..rows.len) |r| {
            if (@abs(rows[r][col]) > @abs(rows[best][col])) best = r;
        }
        if (@abs(rows[best][col]) < eps) continue;
        std.mem.swap([]f64, &rows[pivot_row], &rows[best]);

        const pivot = rows[pivot_row];
        const scale = pivot[col];
        for (pivot) |*v| v.* /= scale;

        for (rows, 0..) |row, r| {
            if (r == pivot_row) continue;
            const factor = row[col];
            if (@abs(factor) < eps) continue;
            for (row, pivot) |*v, p| v.* -= factor * p;
        }
        pivot_row += 1;
    }
}

/// Reads a location's coordinates; fails if the system does not pin it down.
fn lookup(system: *System, width: usize, name: []const u8) ![2]i64 {
    const col = system.columns.get(name) orelse return error.UnknownLocation;
    for (system.rows.items) |row| {
        if (@abs(row[col] - 1) > eps) continue;
        for (row[0 .. width - 2], 0..) |v, c| {
            if (c != col and @abs(v) > eps) return error.Underdetermined;
        }
        return .{ @intFromFloat(@round(row[width - 2])), @intFromFloat(@round(row[width - 1])) };
    }
    return error.UnknownLocation;
}
