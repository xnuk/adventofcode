const std = @import("std");
const File = std.Io.File;
const FixedBufferAllocator = std.heap.FixedBufferAllocator;
const ArrayList = std.ArrayList;
const Allocator = std.mem.Allocator;
const AutoHashMap = std.AutoHashMap;

const Op = enum(u4) {
    append,
    mul,
    div,
    replace,
    oct,
    bksp,

    fn run(self: Op, arg1: u8, arg2: u8, display: u32) u32 {
        const a = @as(u32, arg1);
        const b = @as(u32, arg2);

        return switch (self) {
            .append => display * 10 + a,
            .mul => display * a,
            .div => display / a,
            .replace => blk: {
                if (display == 0 and a == 0) break :blk b;

                var disp = display;
                var res: u32 = 0;
                var ten: u32 = 1;

                while (disp > 0) {
                    const d = disp % 10;
                    const digit = if (d == a) b else d;

                    res += digit * ten;
                    disp /= 10;
                    ten *= 10;
                }

                break :blk res;
            },
            .oct => blk: {
                var disp = display;
                var res: u32 = 0;
                var ten: u32 = 1;

                while (disp > 0) {
                    res += (disp % 8) * ten;
                    disp /= 8;
                    ten *= 10;
                }

                break :blk res;
            },
            .bksp => display / 10,
        };
    }
};

const Command = struct {
    op: Op,
    arg1: u4,
    arg2: u4,

    fn run(self: Command, display: u32) u32 {
        return self.op.run(self.arg1, self.arg2, display);
    }

    fn parse(str: []const u8) ?struct { Command, usize } {
        var offset: usize = 0;
        while (offset < str.len and str[offset] != '[') offset += 1;

        var result = Command{ .op = Op.append, .arg1 = 10, .arg2 = 10 };
        while (offset < str.len) {
            const ch = str[offset];

            switch (ch) {
                ']' => {
                    offset += 1;
                    return .{ result, offset };
                },

                '0'...'9' => {
                    const d: u4 = @intCast(ch - '0');
                    if (result.arg1 == 10) {
                        result.arg1 = d;
                    } else {
                        result.arg2 = d;
                    }
                },

                '*' => result.op = .mul,
                '/' => result.op = .div,
                '>' => result.op = .replace,
                'o' => result.op = .oct,
                'b' => result.op = .bksp,
                else => {},
            }

            offset += 1;
        }

        return null;
    }
};

fn parse_commands(
    allocator: Allocator,
    str: []const u8,
) Allocator.Error!ArrayList(Command) {
    var commands: ArrayList(Command) = try .initCapacity(allocator, 16);

    var offset: usize = 0;
    while (Command.parse(str[offset..])) |result| {
        const command, const len = result;
        offset += len;
        try commands.append(allocator, command);
    }

    return commands;
}

fn part1(allocator: Allocator, str: []const u8) Allocator.Error!u32 {
    var commands = try parse_commands(allocator, str);
    defer commands.deinit(allocator);

    var set: AutoHashMap(u32, void) = .init(allocator);
    defer set.deinit();

    for (commands.items) |a| {
        const display1 = a.run(0);
        try set.put(display1, {});

        for (commands.items) |b| {
            const display2 = b.run(display1);
            try set.put(display2, {});

            for (commands.items) |c| {
                const display3 = c.run(display2);
                try set.put(display3, {});
            }
        }
    }

    var keys = set.keyIterator();
    var sum: u32 = 0;

    while (keys.next()) |num| {
        sum += num.*;
    }

    return sum;
}

test "part 1" {
    const expectEqual = std.testing.expectEqual;
    const allocator = std.testing.allocator;
    try expectEqual(4268, try part1(allocator, "[9] [*9] [/2] [1->9] [oct] [bksp]"));
}

fn part2(allocator: Allocator, str: []const u8) Allocator.Error!u32 {
    var commands = try parse_commands(allocator, str);
    defer commands.deinit(allocator);

    var visited: [10000]bool = @splat(false);
    var stack: ArrayList(u16) = .empty;
    defer stack.deinit(allocator);
    try stack.append(allocator, 0);

    while (stack.pop()) |display| {
        if (visited[display]) continue;
        visited[display] = true;

        for (commands.items) |command| {
            const next_display = command.run(display);
            if (next_display >= 10000 or visited[next_display]) continue;
            try stack.append(allocator, @intCast(next_display));
        }
    }

    var sum: u32 = 0;
    for (visited, 0..) |v, i| {
        if (v) sum += @intCast(i);
    }

    return sum;
}

test "part 2" {
    const expectEqual = std.testing.expectEqual;
    const allocator = std.testing.allocator;
    try expectEqual(35332647, try part2(allocator, "[9] [*9] [/2] [1->9] [oct] [bksp]"));
}

pub fn main(init: std.process.Init) !void {
    var buf: [128]u8 = undefined;

    var stdin = File.stdin();
    defer stdin.close(init.io);
    var stdin_reader = stdin.reader(init.io, &buf);
    const reader = &stdin_reader.interface;
    const line = reader.takeDelimiter('\n') catch null orelse &.{};

    const p1 = try part1(init.arena.allocator(), line);
    const p2 = try part2(init.arena.allocator(), line);

    var stdout = File.stdout();
    defer stdout.close(init.io);
    var stdout_writer = stdout.writer(init.io, &buf);
    const writer = &stdout_writer.interface;
    defer writer.flush() catch {};

    try writer.print("part 1: {d}\n", .{p1});
    try writer.print("part 2: {d}\n", .{p2});
}
