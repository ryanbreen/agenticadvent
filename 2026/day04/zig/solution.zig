const std = @import("std");

const wildcard = '?';

/// Returns true if `barcode` is consistent with repeating some `period`-long
/// pattern, using `slots` (len >= period) as scratch space.
fn fitsPeriod(barcode: []const u8, period: usize, slots: []u8) bool {
    const pattern = slots[0..period];
    @memset(pattern, wildcard);
    var slot: usize = 0;
    for (barcode) |c| {
        if (c != wildcard) {
            if (pattern[slot] == wildcard) {
                pattern[slot] = c;
            } else if (pattern[slot] != c) {
                return false;
            }
        }
        slot += 1;
        if (slot == period) slot = 0;
    }
    return true;
}

/// Fewest instructions needed to print `barcode`: its shortest consistent period.
fn minInstructions(barcode: []const u8, slots: []u8) usize {
    var period: usize = 1;
    while (period < barcode.len) : (period += 1) {
        if (fitsPeriod(barcode, period, slots)) return period;
    }
    return @max(barcode.len, 1);
}

fn part1(input: []const u8, slots: []u8) usize {
    var total: usize = 0;
    var lines = std.mem.tokenizeAny(u8, input, "\r\n");
    while (lines.next()) |line| total += minInstructions(line, slots);
    return total;
}

fn part2(input: []const u8, joined: []u8, slots: []u8) usize {
    var len: usize = 0;
    var lines = std.mem.tokenizeAny(u8, input, "\r\n");
    while (lines.next()) |line| {
        @memcpy(joined[len..][0..line.len], line);
        len += line.len;
    }
    return minInstructions(joined[0..len], slots);
}

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;
    const io = init.io;

    const input = try std.Io.Dir.cwd().readFileAlloc(io, "../input.txt", gpa, .limited(1 << 26));
    defer gpa.free(input);

    const scratch = try gpa.alloc(u8, input.len * 2 + 1);
    defer gpa.free(scratch);
    const slots = scratch[0 .. input.len + 1];
    const joined = scratch[input.len + 1 ..];

    const p1 = part1(input, slots);
    const p2 = part2(input, joined, slots);

    std.debug.print("Part 1: {d}\n", .{p1});
    std.debug.print("Part 2: {d}\n", .{p2});
}
