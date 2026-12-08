const std = @import("std");

const part2_offset: u64 = 100_000_000_000_000;

const Params = struct {
    seed: []const u8,
    start: u64,
    len: u64,
};

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;
    const io = init.io;

    const input = try std.Io.Dir.cwd().readFileAlloc(io, "../input.txt", gpa, .limited(1 << 16));
    defer gpa.free(input);

    const params = try parse(input);

    var out_buf: [256]u8 = undefined;
    var out = std.Io.File.stdout().writer(io, &out_buf);
    try out.interface.writeAll("Part 1: ");
    try writePassword(&out.interface, params, params.start);
    try out.interface.writeAll("\nPart 2: ");
    try writePassword(&out.interface, params, params.start + part2_offset);
    try out.interface.writeByte('\n');
    try out.interface.flush();
}

fn parse(input: []const u8) !Params {
    var lines = std.mem.tokenizeAny(u8, input, "\r\n");
    return .{
        .seed = try fieldValue(lines.next()),
        .start = try std.fmt.parseInt(u64, try fieldValue(lines.next()), 10),
        .len = try std.fmt.parseInt(u64, try fieldValue(lines.next()), 10),
    };
}

fn fieldValue(line: ?[]const u8) ![]const u8 {
    const text = line orelse return error.MissingField;
    const colon = std.mem.indexOfScalar(u8, text, ':') orelse return error.BadField;
    return std.mem.trim(u8, text[colon + 1 ..], " ");
}

/// Writes `params.len` letters starting at the 1-based position `start`.
fn writePassword(w: *std.Io.Writer, params: Params, start: u64) !void {
    for (0..params.len) |i| {
        try w.writeByte(letterAt(params.seed, start - 1 + i));
    }
}

/// Length of the string after `step` steps: each step N appends N letters.
fn lengthAfter(seed_len: u64, step: u64) u64 {
    return seed_len + step * (step + 1) / 2;
}

/// Letter at 0-based index `start_pos` of the infinitely extended string.
/// A letter appended at step k is a reversed copy of an earlier letter,
/// and that source index is far smaller, so this converges in a few hops.
fn letterAt(seed: []const u8, start_pos: u64) u8 {
    var pos = start_pos;
    while (pos >= seed.len) {
        const excess: f64 = @floatFromInt(pos - seed.len);
        var k: u64 = @intFromFloat(@sqrt(2 * excess));
        while (lengthAfter(seed.len, k) <= pos) k += 1;
        while (k > 1 and lengthAfter(seed.len, k - 1) > pos) k -= 1;

        const offset = pos - lengthAfter(seed.len, k - 1);
        pos = 2 * k - 2 - offset;
    }
    return seed[pos];
}
