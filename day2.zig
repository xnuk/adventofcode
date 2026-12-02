const std = @import("std");
const File = std.Io.File;
const testing = std.testing;

fn part1(str: []const u8) u16 {
    const waypoint = "roygbvroygbv";
    var offset: usize = 0;
    var distance: u16 = 0;

    for (str) |c| {
        const start = offset;
        while (offset < waypoint.len) {
            offset += 1;
            if (waypoint[offset] == c) break;
        } else {
            break;
        }
        distance += @intCast(offset - start);
        offset %= 6;
    }

    return distance;
}

test "part 1" {
    try testing.expectEqual(11, part1("roygbv"));
    try testing.expectEqual(30, part1("vbgyor"));
    try testing.expectEqual(35, part1("vvvvvv"));
    try testing.expectEqual(35, part1("vvvvvv\n"));
}

fn part2(str: []const u8) u16 {
    var counts: [6]u16 = @splat(0);
    for (str) |c| {
        switch (c) {
            'r' => counts[0] += 1,
            'o' => counts[1] += 1,
            'y' => counts[2] += 1,
            'g' => counts[3] += 1,
            'b' => counts[4] += 1,
            'v' => counts[5] += 1,
            else => break,
        }
    }

    var distance: u16 = 0;
    const offsets: [6]u8 = .{ 0, 5, 4, 3, 2, 1 };
    var before_offset: u8 = 6;

    for (offsets) |offset| {
        const count = counts[offset];
        if (count == 0) continue;

        var dist = (offset + 6 - before_offset) % 6;
        if (dist == 0) dist = 6;
        distance += dist + (count - 1) * 6;

        before_offset = offset;
    }

    return distance;
}

test "part 2" {
    try testing.expectEqual(32, part2("rybryb"));
    try testing.expectEqual(32, part2("rybryb\n"));
    try testing.expectEqual(32, part2("rrbbyy"));
    try testing.expectEqual(33, part2("vrvbvg"));
    try testing.expectEqual(55, part2("groovyyoyo"));
    try testing.expectEqual(103, part2("roygbvroygbvroygbv"));
}

pub fn main(init: std.process.Init) !void {
    var buf: [2048]u8 = undefined;
    var str: []const u8 = undefined;
    {
        var stdin = File.stdin();
        defer stdin.close(init.io);
        var stdin_reader = stdin.reader(init.io, &buf);
        const s = try stdin_reader.interface.takeDelimiter('\n') orelse &.{};
        str = s;
    }

    const p1 = part1(str);
    const p2 = part2(str);

    var stdout = File.stdout();
    defer stdout.close(init.io);
    var stdout_writer = stdout.writer(init.io, &buf);
    const writer = &stdout_writer.interface;
    defer writer.flush() catch {};

    try writer.print("part 1: {d}\n", .{p1});
    try writer.print("part 2: {d}\n", .{p2});
}
