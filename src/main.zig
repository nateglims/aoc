const std = @import("std");
const day1 = @import("day1.zig");

pub fn main() !void {
    const result = day1.run();

    const stdout_file = std.io.getStdOut().writer();
    var bw = std.io.bufferedWriter(stdout_file);
    const stdout = bw.writer();

    try stdout.print("{d}\n", .{result});

    try bw.flush(); // don't forget to flush!
}
