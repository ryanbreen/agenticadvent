const std = @import("std");

const Count = struct {
    id: u64,
    n: u32,

    fn moreCommon(_: void, a: Count, b: Count) bool {
        return a.n > b.n;
    }
};

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;
    const io = init.io;

    const input = try std.Io.Dir.cwd().readFileAlloc(io, "../input.txt", gpa, .limited(1 << 26));
    defer gpa.free(input);

    var tally: std.AutoHashMapUnmanaged(u64, u32) = .empty;
    defer tally.deinit(gpa);

    var lines = std.mem.tokenizeAny(u8, input, "\r\n ");
    while (lines.next()) |line| {
        const id = try std.fmt.parseInt(u64, line, 10);
        const slot = try tally.getOrPut(gpa, id);
        if (!slot.found_existing) slot.value_ptr.* = 0;
        slot.value_ptr.* += 1;
    }

    const counts = try gpa.alloc(Count, tally.count());
    defer gpa.free(counts);
    var it = tally.iterator();
    for (counts) |*c| {
        const e = it.next().?;
        c.* = .{ .id = e.key_ptr.*, .n = e.value_ptr.* };
    }
    std.mem.sort(Count, counts, {}, Count.moreCommon);

    if (counts.len < 3) return error.NotEnoughIds;

    var out_buf: [128]u8 = undefined;
    var out = std.Io.File.stdout().writer(io, &out_buf);
    try out.interface.print("Part 1: {d}\n", .{product(counts[0..3])});
    try out.interface.print("Part 2: {d}\n", .{product(counts[counts.len - 3 ..])});
    try out.interface.flush();
}

fn product(top: []const Count) u64 {
    var result: u64 = 1;
    for (top) |c| result *= c.id;
    return result;
}
