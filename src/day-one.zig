const std = @import("std");
const in = @import("lib/input.zig");

pub fn main(init: std.process.Init) !void {
    var gpa = std.heap.DebugAllocator(.{}){};
    defer {
        const status = gpa.deinit();
        if (status == .leak) @panic("MEM LEAK");
    }

    const allocator = gpa.allocator();

    const ir = try in.Input.from_file(allocator, init.io, "inputs/day1.input");
    defer ir.deinit(allocator);

    //
    var left: std.ArrayList(i32) = .empty;
    var right: std.ArrayList(i32) = .empty;
    defer left.deinit(allocator);
    defer right.deinit(allocator);

    for (ir.buf) |line| {
        var iter = std.mem.splitSequence(u8, line, "   ");
        const val = iter.next().?;
        try left.append(allocator, try std.fmt.parseInt(i32, val, 10));
        const valr = iter.next().?;
        try right.append(allocator, try std.fmt.parseInt(i32, valr, 10));
    }
    std.mem.sort(i32, left.items, {}, lessThan);
    std.mem.sort(i32, right.items, {}, lessThan);

    //
    const res = try day1_part1(left, right);
    std.debug.print("Part 1 Result: {d}\n", .{res});

    const res_part2 = try day1_part2(left, right);
    std.debug.print("Part 2 Result: {d}\n", .{res_part2});
}

fn day1_part1(left: std.ArrayList(i32), right: std.ArrayList(i32)) !i32 {
    var total: i32 = 0;
    for (left.items, right.items) |lval, rval| {
        total += abs(@TypeOf(lval), lval - rval);
    }

    return total;
}

fn day1_part2(left: std.ArrayList(i32), right: std.ArrayList(i32)) !i32 {
    var total: i32 = 0;
    for (left.items) |lval| {
        total += lval * count_item(i32, right.items, lval);
    }

    return total;
}

fn lessThan(_: void, lhs: i32, rhs: i32) bool {
    return lhs < rhs;
}

fn abs(comptime T: type, val: T) T {
    return if (val > 0) val else -val;
}

fn count_item(comptime T: type, list: []T, val: T) i32 {
    var count: i32 = 0;
    for (list) |item| {
        if (item > val) {
            break;
        } else if (item == val) {
            count += 1;
        }
    }
    return count;
}

test "Part 1 from Sample Input" {
    const allocator = std.testing.allocator;
    const input =
        \\3   4
        \\4   3
        \\2   5
        \\1   3
        \\3   9
        \\3   3
    ;
    const ir = try in.Input.from_string(input, allocator);
    defer ir.deinit(allocator);
    var left: std.ArrayList(i32) = .empty;
    var right: std.ArrayList(i32) = .empty;
    defer left.deinit(allocator);
    defer right.deinit(allocator);

    for (ir.buf) |line| {
        var iter = std.mem.splitSequence(u8, line, "   ");
        const val = iter.next().?;
        try left.append(allocator, try std.fmt.parseInt(i32, val, 10));
        const valr = iter.next().?;
        try right.append(allocator, try std.fmt.parseInt(i32, valr, 10));
    }
    std.mem.sort(i32, left.items, {}, lessThan);
    std.mem.sort(i32, right.items, {}, lessThan);

    const res = try day1_part1(left, right);
    try std.testing.expectEqual(11, res);
}

test "Part 2 from Sample Input" {
    const allocator = std.testing.allocator;
    const input =
        \\3   4
        \\4   3
        \\2   5
        \\1   3
        \\3   9
        \\3   3
    ;
    const ir = try in.Input.from_string(input, allocator);
    defer ir.deinit(allocator);
    var left: std.ArrayList(i32) = .empty;
    var right: std.ArrayList(i32) = .empty;
    defer left.deinit(allocator);
    defer right.deinit(allocator);

    for (ir.buf) |line| {
        var iter = std.mem.splitSequence(u8, line, "   ");
        const val = iter.next().?;
        try left.append(allocator, try std.fmt.parseInt(i32, val, 10));
        const valr = iter.next().?;
        try right.append(allocator, try std.fmt.parseInt(i32, valr, 10));
    }
    std.mem.sort(i32, left.items, {}, lessThan);
    std.mem.sort(i32, right.items, {}, lessThan);

    const res = try day1_part2(left, right);
    try std.testing.expectEqual(31, res);
}
