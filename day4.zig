const std = @import("std");
const File = std.Io.File;
const mem = std.mem;
const expectEqual = std.testing.expectEqual;
const FixedBufferAllocator = std.heap.FixedBufferAllocator;
const ArrayList = std.ArrayList;

fn matches(
    allocator: mem.Allocator,
    prefix_len: u32,
    trimmed: []const u8,
) mem.Allocator.Error!bool {
    var real_pattern = try allocator.alloc(u8, prefix_len);
    defer allocator.free(real_pattern);
    @memcpy(real_pattern, trimmed[0..prefix_len]);

    for (trimmed, 0..trimmed.len) |ch, i| {
        if (ch == '?') continue;

        const pattern_index = i % prefix_len;
        const p = real_pattern[pattern_index];

        if (p == '?') {
            real_pattern[pattern_index] = ch;
            continue;
        }

        if (p != ch) return false;
    }

    return true;
}

fn solve(allocator: mem.Allocator, line: []const u8) mem.Allocator.Error!u16 {
    const trimmed = mem.trim(u8, line, "?");
    if (trimmed.len <= 1) return 1;

    for (1..trimmed.len) |len| {
        const match = try matches(allocator, @intCast(len), trimmed);
        if (match) {
            return @intCast(len);
        }
    }

    return @intCast(trimmed.len);
}

test "part 1" {
    var buf: [16]u8 = undefined;
    var fba: FixedBufferAllocator = .init(&buf);

    try expectEqual(3, try solve(fba.allocator(), "rgbrgbrgbr"));
    try expectEqual(2, try solve(fba.allocator(), "?rv"));
    try expectEqual(5, try solve(fba.allocator(), "o??v???y"));
    try expectEqual(4, try solve(fba.allocator(), "??bg?v??"));
    try expectEqual(1, try solve(fba.allocator(), "??b?????"));
    try expectEqual(1, try solve(fba.allocator(), "???"));
    try expectEqual(1, try solve(fba.allocator(), "r???"));
    try expectEqual(1, try solve(fba.allocator(), "??vv??"));
}

test "part 2" {
    const long_barcode = "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r";
    try expectEqual(16, try solve(std.testing.allocator, long_barcode));
}

pub fn main(init: std.process.Init) !void {
    var buf: [128]u8 = undefined;

    var stdin = File.stdin();
    defer stdin.close(init.io);
    var stdin_reader = stdin.reader(init.io, &buf);
    const reader = &stdin_reader.interface;

    var mini_buf: [16]u8 = undefined;
    var fba: FixedBufferAllocator = .init(&mini_buf);

    var part1: u16 = 0;
    var part2: u16 = 0;

    {
        var long_barcode: ArrayList(u8) = try .initCapacity(init.gpa, 8192);
        defer long_barcode.deinit(init.gpa);

        while (reader.takeDelimiter('\n') catch null) |line| {
            const trimmed = mem.trim(u8, line, "\r\n");
            if (trimmed.len == 0) continue;

            try long_barcode.appendSlice(init.gpa, trimmed);
            part1 += try solve(fba.allocator(), trimmed);
        }

        part2 = try solve(init.gpa, long_barcode.items);
    }

    var stdout = File.stdout();
    defer stdout.close(init.io);
    var stdout_writer = stdout.writer(init.io, &buf);
    const writer = &stdout_writer.interface;
    defer writer.flush() catch {};

    try writer.print("part 1: {d}\n", .{part1});
    try writer.print("part 2: {d}\n", .{part2});
}
