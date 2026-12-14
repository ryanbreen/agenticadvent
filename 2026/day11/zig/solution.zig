const std = @import("std");

const Allocator = std.mem.Allocator;

const Cond = enum { always, less, greater };

const Instr = struct {
    /// true: acc = x - acc, false: acc = acc + x
    reflect: bool,
    x: i64,
    cond: Cond,
    y: i64,

    fn applies(self: Instr, acc: i64) bool {
        return switch (self.cond) {
            .always => true,
            .less => acc < self.y,
            .greater => acc > self.y,
        };
    }

    fn run(self: Instr, acc: i64) i64 {
        if (!self.applies(acc)) return acc;
        return if (self.reflect) self.x - acc else acc + self.x;
    }
};

/// Inclusive integer range. i128 leaves headroom for the unbounded condition ranges.
const Range = struct {
    lo: i128,
    hi: i128,

    fn lessThan(_: void, a: Range, b: Range) bool {
        return a.lo < b.lo;
    }
};

const unbounded: i128 = 1 << 100;

fn parseInstr(line: []const u8) !Instr {
    var it = std.mem.tokenizeScalar(u8, line, ' ');
    _ = it.next(); // acc
    _ = it.next(); // =
    const first = it.next() orelse return error.BadInput;
    var instr: Instr = undefined;
    if (std.mem.eql(u8, first, "acc")) {
        _ = it.next(); // +
        instr = .{ .reflect = false, .x = try std.fmt.parseInt(i64, it.next() orelse return error.BadInput, 10), .cond = .always, .y = 0 };
    } else {
        _ = it.next(); // -
        _ = it.next(); // acc
        instr = .{ .reflect = true, .x = try std.fmt.parseInt(i64, first, 10), .cond = .always, .y = 0 };
    }
    if (it.next()) |_| { // if
        _ = it.next(); // acc
        const op = it.next() orelse return error.BadInput;
        instr.cond = if (op[0] == '<') .less else .greater;
        instr.y = try std.fmt.parseInt(i64, it.next() orelse return error.BadInput, 10);
    }
    return instr;
}

fn parse(allocator: Allocator, input: []const u8) ![]Instr {
    var program: std.ArrayList(Instr) = .empty;
    var lines = std.mem.tokenizeScalar(u8, input, '\n');
    while (lines.next()) |line| try program.append(allocator, try parseInstr(line));
    return program.toOwnedSlice(allocator);
}

fn part1(program: []const Instr) i64 {
    var acc: i64 = 2026;
    for (program) |instr| acc = instr.run(acc);
    return acc;
}

/// Sorts and merges overlapping or adjacent ranges in place; returns the new length.
fn normalize(ranges: []Range) usize {
    std.mem.sort(Range, ranges, {}, Range.lessThan);
    var n: usize = 0;
    for (ranges) |r| {
        if (n > 0 and r.lo <= ranges[n - 1].hi + 1) {
            ranges[n - 1].hi = @max(ranges[n - 1].hi, r.hi);
        } else {
            ranges[n] = r;
            n += 1;
        }
    }
    return n;
}

fn clip(out: *std.ArrayList(Range), allocator: Allocator, r: Range, lo: i128, hi: i128) !void {
    const clipped: Range = .{ .lo = @max(r.lo, lo), .hi = @min(r.hi, hi) };
    if (clipped.lo <= clipped.hi) try out.append(allocator, clipped);
}

/// Walks the program backwards, keeping the set of accumulator values that still
/// end at 2026, and returns how many integers that set holds at the start.
fn part2(allocator: Allocator, program: []const Instr) !i128 {
    var current: std.ArrayList(Range) = .empty;
    var next: std.ArrayList(Range) = .empty;
    try current.append(allocator, .{ .lo = 2026, .hi = 2026 });

    var i = program.len;
    while (i > 0) {
        i -= 1;
        const instr = program[i];
        const x: i128 = instr.x;
        const y: i128 = instr.y;
        const applied_lo: i128, const applied_hi: i128 = switch (instr.cond) {
            .always => .{ -unbounded, unbounded },
            .less => .{ -unbounded, y - 1 },
            .greater => .{ y + 1, unbounded },
        };
        const skipped_lo: i128, const skipped_hi: i128 = switch (instr.cond) {
            .always => .{ 1, 0 },
            .less => .{ y, unbounded },
            .greater => .{ -unbounded, y },
        };

        next.clearRetainingCapacity();
        for (current.items) |r| {
            const source: Range = if (instr.reflect)
                .{ .lo = x - r.hi, .hi = x - r.lo }
            else
                .{ .lo = r.lo - x, .hi = r.hi - x };
            try clip(&next, allocator, source, applied_lo, applied_hi);
            try clip(&next, allocator, r, skipped_lo, skipped_hi);
        }
        const len = normalize(next.items);
        next.shrinkRetainingCapacity(len);
        std.mem.swap(std.ArrayList(Range), &current, &next);
    }

    var total: i128 = 0;
    for (current.items) |r| total += r.hi - r.lo + 1;
    return total;
}

pub fn main(init: std.process.Init) !void {
    const allocator = init.arena.allocator();

    const input = try std.Io.Dir.cwd().readFileAlloc(init.io, "../input.txt", allocator, .limited(1 << 24));
    const program = try parse(allocator, input);

    std.debug.print("Part 1: {d}\n", .{part1(program)});
    std.debug.print("Part 2: {d}\n", .{try part2(allocator, program)});
}
