const std = @import("std");
const ArrayList = std.ArrayList;
const Allocator = std.mem.Allocator;

pub fn from_str(input: []const u8, allocator: *const Allocator) *[]const u8 {
    var result = ArrayList([]u8).init(allocator.*);

    // Make reader from string.

    
    var buffer = undefined;

    result.append(try readLine(null, &buffer).?);

    return result.items;
}

fn readLine(reader: anytype, buffer: []u8) !?[]const u8 {
    const line = try reader.readUntilDelimiterOrEof(buffer, '\n') orelse return null;

    return line;
}

test "test on some input" {
    const test_allocator = std.testing.allocator;
    const testing = std.testing;

    const result = from_str("test\ninput", &test_allocator);

    testing.expect(result.len == 2);
}
