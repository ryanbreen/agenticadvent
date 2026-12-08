const std = @import("std");

const colors = 6;

fn index(c: u8) ?u3 {
    return switch (c) {
        'r' => 0,
        'o' => 1,
        'y' => 2,
        'g' => 3,
        'b' => 4,
        'v' => 5,
        else => null,
    };
}

/// Distance from `from` to the next waypoint of color `to` (a full lap if equal).
fn distance(from: u8, to: u8) u64 {
    const d = (to + colors - from) % colors;
    return if (d == 0) colors else d;
}

fn part1(program: []const u8) u64 {
    var pos: u8 = 0;
    var total: u64 = 0;
    for (program) |c| {
        const to = index(c) orelse continue;
        total += distance(pos, to);
        pos = to;
    }
    return total;
}

fn part2(program: []const u8) u64 {
    var counts = @as([colors]u64, @splat(0));
    var remaining: u64 = 0;
    for (program) |c| {
        const to = index(c) orelse continue;
        counts[to] += 1;
        remaining += 1;
    }

    var pos: u8 = 0;
    var total: u64 = 0;
    while (remaining > 0) {
        // Furthest available color: a full lap back to `pos`, then one step less, and so on.
        var step: u8 = colors;
        while (step > 0) : (step -= 1) {
            const to: u8 = @intCast((pos + step) % colors);
            if (counts[to] == 0) continue;
            // Consume every instruction of this color in one go; each is a full lap.
            if (step == colors) {
                total += counts[to] * colors;
                remaining -= counts[to];
                counts[to] = 0;
            } else {
                total += step;
                counts[to] -= 1;
                remaining -= 1;
                pos = to;
            }
            break;
        }
    }
    return total;
}

pub fn main(init: std.process.Init) !void {
    const data = try std.Io.Dir.cwd().readFileAlloc(init.io, "../input.txt", init.arena.allocator(), .unlimited);
    const program = std.mem.trim(u8, data, &std.ascii.whitespace);

    std.debug.print("Part 1: {d}\n", .{part1(program)});
    std.debug.print("Part 2: {d}\n", .{part2(program)});
}
