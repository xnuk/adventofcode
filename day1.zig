const std = @import("std");

const Entry = struct {
    value: u16,
    count: u16,
};

fn entryLessThan(_: void, a: Entry, b: Entry) bool {
    return a.count < b.count;
}

pub fn main(init: std.process.Init) !void {
    var stdin = std.Io.File.stdin();
    defer stdin.close(init.io);

    var read_buf: [1024]u8 = undefined;
    var stdin_reader = stdin.reader(init.io, &read_buf);
    const reader = &stdin_reader.interface;

    var map: std.hash_map.AutoHashMap(u16, u16) = .init(init.gpa);
    defer map.deinit();

    while (try reader.takeDelimiter('\n')) |line| {
        const trimmed = std.mem.trim(u8, line, " \r\n");
        const num = std.fmt.parseUnsigned(u16, trimmed, 10) catch continue;
        const entry = map.getOrPutValue(num, 0) catch break;
        entry.value_ptr.* += 1;
    }

    var maxes: [3]Entry = @splat(.{ .value = 0, .count = 0 });
    var mins: [3]Entry = @splat(.{ .value = 0, .count = 0xFFFF });

    var iter = map.iterator();
    while (iter.next()) |entry| {
        const value = entry.key_ptr.*;
        const count = entry.value_ptr.*;

        const max_smallest = &maxes[0];
        if (max_smallest.count < count) {
            max_smallest.count = count;
            max_smallest.value = value;
            std.mem.sortUnstable(Entry, &maxes, {}, entryLessThan);
        }

        const min_greatest = &mins[2];
        if (min_greatest.count > count) {
            min_greatest.count = count;
            min_greatest.value = value;
            std.mem.sortUnstable(Entry, &mins, {}, entryLessThan);
        }
    }

    const part1 = @as(u64, maxes[0].value) * @as(u64, maxes[1].value) * @as(u64, maxes[2].value);
    std.debug.print("part 1: {d}\n", .{part1});

    const part2 = @as(u64, mins[0].value) * @as(u64, mins[1].value) * @as(u64, mins[2].value);
    std.debug.print("part 2: {d}\n", .{part2});
}
