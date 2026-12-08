const std = @import("std");

const Op = union(enum) {
    append: struct { digits: u64, width: u64 },
    mul: u64,
    div: u64,
    replace: struct { from: u8, to: u8 },
    oct,
    bksp,

    fn parse(token: []const u8) !Op {
        const body = std.mem.trim(u8, token, "[]");
        if (std.mem.eql(u8, body, "oct")) return .oct;
        if (std.mem.eql(u8, body, "bksp")) return .bksp;
        if (std.mem.indexOf(u8, body, "->")) |at| {
            return .{ .replace = .{
                .from = try std.fmt.parseInt(u8, body[0..at], 10),
                .to = try std.fmt.parseInt(u8, body[at + 2 ..], 10),
            } };
        }
        switch (body[0]) {
            '*' => return .{ .mul = try std.fmt.parseInt(u64, body[1..], 10) },
            '/' => return .{ .div = try std.fmt.parseInt(u64, body[1..], 10) },
            else => {
                var width: u64 = 1;
                for (body) |_| width *= 10;
                return .{ .append = .{ .digits = try std.fmt.parseInt(u64, body, 10), .width = width } };
            },
        }
    }

    fn apply(op: Op, value: u64) u64 {
        switch (op) {
            .append => |a| return if (value == 0) a.digits else value * a.width + a.digits,
            .mul => |m| return value * m,
            .div => |d| return value / d,
            .bksp => return value / 10,
            .replace => |r| {
                var result: u64 = 0;
                var place: u64 = 1;
                var rest = value;
                while (true) {
                    const digit: u8 = @intCast(rest % 10);
                    result += place * (if (digit == r.from) r.to else digit);
                    place *= 10;
                    rest /= 10;
                    if (rest == 0) break;
                }
                return result;
            },
            .oct => {
                var result: u64 = 0;
                var place: u64 = 1;
                var rest = value;
                while (rest != 0) : (rest /= 8) {
                    result += place * (rest % 8);
                    place *= 10;
                }
                return result;
            },
        }
    }
};

const max_value = 9999;

fn part1(allocator: std.mem.Allocator, ops: []const Op) !u64 {
    var seen: std.AutoHashMapUnmanaged(u64, void) = .empty;
    defer seen.deinit(allocator);
    var frontier: std.ArrayList(u64) = .empty;
    defer frontier.deinit(allocator);
    var next: std.ArrayList(u64) = .empty;
    defer next.deinit(allocator);

    try seen.put(allocator, 0, {});
    try frontier.append(allocator, 0);
    for (0..3) |_| {
        next.clearRetainingCapacity();
        for (frontier.items) |value| {
            for (ops) |op| {
                const result = op.apply(value);
                if ((try seen.getOrPut(allocator, result)).found_existing) continue;
                try next.append(allocator, result);
            }
        }
        std.mem.swap(std.ArrayList(u64), &frontier, &next);
    }

    var sum: u64 = 0;
    var it = seen.keyIterator();
    while (it.next()) |key| sum += key.*;
    return sum;
}

fn part2(ops: []const Op) u64 {
    var seen: [max_value + 1]bool = @splat(false);
    var stack: [max_value + 1]u16 = undefined;
    var len: usize = 1;
    stack[0] = 0;
    seen[0] = true;

    var sum: u64 = 0;
    while (len > 0) {
        len -= 1;
        const value = stack[len];
        sum += value;
        for (ops) |op| {
            const result = op.apply(value);
            if (result > max_value or seen[result]) continue;
            seen[result] = true;
            stack[len] = @intCast(result);
            len += 1;
        }
    }
    return sum;
}

pub fn main(init: std.process.Init) !void {
    const allocator = init.arena.allocator();
    const data = try std.Io.Dir.cwd().readFileAlloc(init.io, "../input.txt", allocator, .unlimited);

    var ops: std.ArrayList(Op) = .empty;
    var tokens = std.mem.tokenizeAny(u8, data, &std.ascii.whitespace);
    while (tokens.next()) |token| try ops.append(allocator, try Op.parse(token));

    std.debug.print("Part 1: {d}\n", .{try part1(allocator, ops.items)});
    std.debug.print("Part 2: {d}\n", .{part2(ops.items)});
}
