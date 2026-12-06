const std = @import("std");
const File = std.Io.File;
const Allocator = std.mem.Allocator;
const AutoHashMap = std.AutoHashMap;
const ArrayList = std.ArrayList;
const parseUnsigned = std.fmt.parseUnsigned;
const splitAny = std.mem.splitAny;
const divExact = std.math.divExact;

const undefU16 = 65535;

const FourSet = struct {
    items: [4]u16,

    const empty: FourSet = .{ .items = @splat(undefU16) };

    const Iterator = struct {
        set: *const FourSet,
        offset: u8 = 0,

        fn next(self: *FourSet.Iterator) ?u16 {
            while (self.offset < 4) {
                const item = self.set.items[self.offset];
                self.offset += 1;
                if (item != undefU16) return item;
            }
            return null;
        }
    };

    fn iterator(self: *const FourSet) FourSet.Iterator {
        return .{ .set = self };
    }

    fn len(self: FourSet) u8 {
        var count: u8 = 0;
        for (0..4) |i| {
            if (self.items[i] != undefU16) count += 1;
        }
        return count;
    }

    fn push(self: *FourSet, item: u16) void {
        for (0..4) |i| {
            if (self.items[i] == item) return;
        }

        for (0..4) |i| {
            if (self.items[i] == undefU16) {
                self.items[i] = item;
                return;
            }
        }
    }

    fn remove(self: *FourSet, item: u16) void {
        for (0..4) |i| {
            if (self.items[i] == item) self.items[i] = undefU16;
        }
    }

    fn contains(self: FourSet, item: u16) bool {
        for (0..4) |i| {
            if (self.items[i] == item) return true;
        }
        return false;
    }
};

const Graph = AutoHashMap(u16, FourSet);

fn parse(line: []const u8) ?[5]u16 {
    var nums = splitAny(u8, line, "-,\r\n");
    var result: [5]u16 = @splat(undefU16);
    var offset: u8 = 0;

    while (nums.next()) |num| {
        const d = parseUnsigned(u16, num, 10) catch break;
        result[offset] = d;
        offset += 1;
        if (offset >= 5) break;
    }

    if (offset < 2) return null;
    return result;
}

fn push_edge(
    graph: *Graph,
    a: u16,
    b: u16,
) Allocator.Error!void {
    const tuples: [2](struct { u16, u16 }) = .{ .{ a, b }, .{ b, a } };
    for (tuples) |tuple| {
        const x, const y = tuple;
        const entry_a = try graph.getOrPutValue(x, .empty);
        entry_a.value_ptr.push(y);
    }
}

fn remove_node(graph: *Graph, node: u16) void {
    const children = graph.get(node) orelse return;
    var iter = children.iterator();
    while (iter.next()) |child| {
        if (child == undefU16) continue;
        const items = graph.getPtr(child) orelse continue;
        items.remove(node);
    }
    _ = graph.remove(node);
}

fn part1(allocator: Allocator, entries: []const [5]u16) Allocator.Error!u16 {
    var graph: Graph = .init(allocator);
    defer graph.deinit();

    for (entries) |entry| {
        const parent = entry[0];
        for (entry[1..]) |child| {
            if (child == undefU16) break;
            try push_edge(&graph, parent, child);
        }
    }

    var keys: ArrayList(u16) = .empty;
    defer keys.deinit(allocator);

    while (graph.count() > 1) {
        var iter = graph.iterator();
        while (iter.next()) |entry| {
            const count = entry.value_ptr.len();
            if (count < 4) {
                try keys.append(allocator, entry.key_ptr.*);
            }
        }

        while (keys.pop()) |key| {
            remove_node(&graph, key);
        }
    }

    var iter = graph.keyIterator();
    if (iter.next()) |x| {
        return x.*;
    }

    return 0;
}

fn part2(
    allocator: Allocator,
    entries: []const [5]u16,
) Allocator.Error!?struct { u16, u16 } {
    var graph: Graph = .init(allocator);
    defer graph.deinit();

    for (entries) |entry| {
        const parent = entry[0];
        for (entry[1..]) |child| {
            if (child == undefU16) break;
            try push_edge(&graph, parent, child);
        }
    }

    var zero: u16 = undefU16;
    var outer: AutoHashMap(u16, u8) = .init(allocator);
    defer outer.deinit();

    {
        var iter = graph.iterator();
        while (iter.next()) |entry| {
            const len = entry.value_ptr.len();
            if (len >= 4) continue;

            const point = entry.key_ptr.*;
            const is_corner = len == 2;
            try outer.put(point, if (is_corner) 2 else 1);
            if (is_corner and zero == undefU16) zero = point;
        }
    }

    const width, const height = blk: {
        var result: [2]usize = .{ 2, 2 };

        const zero_children = graph.get(zero) orelse return null;
        var zero_iter = zero_children.iterator();

        for (0..2) |i| {
            var current = zero_iter.next() orelse return null;
            var before = zero;
            var end = false;
            while (!end) {
                const children = graph.get(current) orelse return null;
                var iter = children.iterator();
                while (iter.next()) |next| {
                    if (next == before) continue;
                    if (outer.get(next)) |num| {
                        before = current;
                        current = next;
                        result[i] += 1;
                        if (num == 2) end = true;
                        break;
                    }
                }
            }
        }

        break :blk result;
    };

    var square = try allocator.alloc(u16, width * height);
    defer allocator.destroy(&square);

    square[0] = zero;
    {
        const zero_children = graph.get(zero) orelse return null;
        var zero_iter = zero_children.iterator();
        square[1] = zero_iter.next() orelse return null;
        square[width] = zero_iter.next() orelse return null;
    }

    for (1..(width + height - 2)) |diag| {
        var x: usize = @min(diag, width - 1);
        var y: usize = diag - x;

        {
            const top = square[y * width + x];
            const bottom = square[(y + 1) * width + (x - 1)];
            const left = square[y * width + (x - 1)];
            const up = if (y == 0) null else square[(y - 1) * width + x];

            const top_children = graph.get(top) orelse return null;
            const bottom_children = graph.get(bottom) orelse return null;

            var top_iter = top_children.iterator();
            while (top_iter.next()) |near| {
                if (left == near or up == near) continue;
                if (bottom_children.contains(near)) {
                    // down
                    square[(y + 1) * width + x] = near;
                } else if (x + 1 < width) {
                    // right
                    square[y * width + (x + 1)] = near;
                }
            }
        }

        while (x > 0 and y + 2 < height) {
            x -= 1;
            y += 1;

            var nearby: FourSet = .empty;
            nearby.push(square[(y - 1) * width + x]); // up
            nearby.push(square[y * width + (x + 1)]); // right
            if (x > 0) nearby.push(square[y * width + (x - 1)]); // left

            const current = square[y * width + x];
            const children = graph.get(current) orelse return null;
            var children_iter = children.iterator();
            while (children_iter.next()) |child| {
                if (!nearby.contains(child)) {
                    square[(y + 1) * width + x] = child;
                    break;
                }
            }
        }
    }

    const ids: [4]u16 = .{ 1, 2, 3, 2026 };
    var points: [4]struct { i16, i16 } = undefined;
    const base_points: [3]struct { i16, i16 } = .{
        .{ 47, 30 },
        .{ 29, 59 },
        .{ 56, 35 },
    };

    for (ids, 0..4) |id, i| {
        for (square, 0..) |value, index| {
            if (value == id) {
                const y = index / width;
                const x = index % width;
                points[i] = .{ @intCast(x), @intCast(y) };
                break;
            }
        }
    }

    const base_dx = base_points[0][0] - base_points[1][0];
    const base_dy = base_points[0][1] - base_points[1][1];

    for (0..2) |_| {
        // flip
        for (0..4) |i| {
            points[i][0] = -points[i][0];
        }

        for (0..4) |_| {
            // rotate
            for (0..4) |i| {
                const x, const y = points[i];
                points[i] = .{ -y, x };
            }

            const point_dx = points[0][0] - points[1][0];
            const point_dy = points[0][1] - points[1][1];

            const unit_x = divExact(i16, base_dx, point_dx) catch 0;
            const unit_y = divExact(i16, base_dy, point_dy) catch 0;

            if (unit_x != unit_y or unit_x <= 0) continue;
            const unit = unit_x;

            const p3x = (points[2][0] - points[0][0]) * unit + base_points[0][0];
            const p3y = (points[2][1] - points[0][1]) * unit + base_points[0][1];
            const bp3 = base_points[2];
            if (p3x != bp3[0] or p3y != bp3[1]) continue;

            const px = (points[3][0] - points[0][0]) * unit + base_points[0][0];
            const py = (points[3][1] - points[0][1]) * unit + base_points[0][1];

            return .{ @intCast(px), @intCast(py) };
        }
    }

    return null;
}

pub fn main(init: std.process.Init) !void {
    var buf: [128]u8 = undefined;

    var stdin = File.stdin();
    defer stdin.close(init.io);
    var stdin_reader = stdin.reader(init.io, &buf);
    const reader = &stdin_reader.interface;

    const arena_allocator = init.arena.allocator();

    var entries: ArrayList([5]u16) = .empty;
    defer entries.deinit(arena_allocator);

    while (reader.takeDelimiter('\n') catch null) |line| {
        const entry = parse(line) orelse continue;
        try entries.append(arena_allocator, entry);
    }

    const p1 = try part1(arena_allocator, entries.items);
    const p2 = try part2(arena_allocator, entries.items) orelse .{ 0, 0 };

    var stdout = File.stdout();
    defer stdout.close(init.io);
    var stdout_writer = stdout.writer(init.io, &buf);
    const writer = &stdout_writer.interface;
    defer writer.flush() catch {};

    try writer.print("part 1: {d}\n", .{p1});
    try writer.print("part 2: {d},{d}\n", .{ p2[0], p2[1] });
}
