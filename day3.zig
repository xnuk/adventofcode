const std = @import("std");
const File = std.Io.File;
const ArrayList = std.ArrayList;
const math = std.math;
const binarySearch = std.sort.binarySearch;

const Point = struct { x: u8, y: u8 };

fn orderPoint(context: Point, item: Point) math.Order {
    const y = math.order(context.y, item.y);
    return if (y == math.Order.eq) math.order(context.x, item.x) else y;
}

fn solve(points: []const Point) struct { part1: u32, part2: u32 } {
    // x1 < x2 and y1 >= y2 인 점 두 개를 골라서, 그 점을 변으로 하여 아래쪽 변을 찾는다

    var part1_count: u32 = 0;
    var part2_count: u32 = 0;

    for (0..points.len) |l| {
        const p1 = points[l];
        for ((l + 1)..points.len) |r| {
            const p2 = points[r];
            const is_p1_left = p1.x < p2.x;
            const left = if (is_p1_left) p1 else p2;
            const right = if (is_p1_left) p2 else p1;

            if (left.x == right.x or left.y < right.y) continue;
            const dx = left.y - right.y;
            const dy = right.x - left.x;

            const p3 = Point{
                .x = math.add(u8, left.x, dx) catch continue,
                .y = math.add(u8, left.y, dy) catch continue,
            };
            const p4 = Point{
                .x = math.add(u8, right.x, dx) catch continue,
                .y = math.add(u8, right.y, dy) catch continue,
            };
            const p3_index = binarySearch(Point, points, p3, orderPoint);
            const p4_index = binarySearch(Point, points, p4, orderPoint);
            if (p3_index != null and p4_index != null) {
                part2_count += 1;
                if (dx == 0) part1_count += 1;
            }
        }
    }

    return .{ .part1 = part1_count, .part2 = part2_count };
}

pub fn main(init: std.process.Init) !void {
    var buf: [2048]u8 = undefined;

    var stdin = File.stdin();
    defer stdin.close(init.io);
    var stdin_reader = stdin.reader(init.io, &buf);
    const reader = &stdin_reader.interface;

    var points: ArrayList(Point) = .empty;
    defer points.deinit(init.gpa);

    var y: u8 = 0;
    while (try reader.takeDelimiter('\n')) |line| {
        var x: u8 = 0;
        for (line) |ch| {
            if (ch == '#') {
                try points.append(init.gpa, Point{ .x = x, .y = y });
            }
            x += 1;
        }
        y += 1;
    }

    var stdout = File.stdout();
    defer stdout.close(init.io);
    var stdout_writer = stdout.writer(init.io, &buf);
    const writer = &stdout_writer.interface;
    defer writer.flush() catch {};

    const answer = solve(points.items);

    try writer.print("part 1: {d}\n", .{answer.part1});
    try writer.print("part 2: {d}\n", .{answer.part2});
}
