const std = @import("std");
const Io = std.Io;

pub const StrIterator = std.mem.SplitIterator(u8, std.mem.DelimiterType.sequence);

pub const Input = struct {
    buf: [][]const u8,

    pub fn from_file(allocator: std.mem.Allocator, io: Io, filename: []const u8) !Input {
        var lines: std.ArrayList([]const u8) = .empty;
        errdefer lines.deinit(allocator);

        var f: Io.File = try Io.Dir.cwd().openFile(io, filename, .{});
        defer f.close(io);

        var buf: [1024]u8 = undefined;
        var file_reader: Io.File.Reader = f.reader(io, &buf);
        var reader: *Io.Reader = &file_reader.interface;

        while (try reader.takeDelimiter('\n')) |line| {
            const allocated_line = try allocator.dupe(u8, line);
            try lines.append(allocator, allocated_line);
        }

        return Input{ .buf = try lines.toOwnedSlice(allocator) };
    }

    pub fn from_sample(data: []const []const u8, allocator: std.mem.Allocator) !Input {
        var lines: std.ArrayList([]const u8) = .empty;
        errdefer lines.deinit(allocator);

        for (data) |line| {
            try lines.append(allocator, try allocator.dupe(u8, line));
        }

        return Input{ .buf = try lines.toOwnedSlice(allocator) };
    }

    pub fn from_string(input: []const u8, allocator: std.mem.Allocator) !Input {
        var lines: std.ArrayList([]const u8) = .empty;
        errdefer lines.deinit(allocator);

        var n: usize = 0;
        var start: usize = 0;
        while (n < input.len) : (n += 1) {
            if (input[n] == '\n') {
                try lines.append(allocator, try allocator.dupe(u8, input[start..n]));
                start = n + 1;
            }
        }
        try lines.append(allocator, try allocator.dupe(u8, input[start..n]));

        return Input{ .buf = try lines.toOwnedSlice(allocator) };
    }

    pub fn deinit(self: *const Input, allocator: std.mem.Allocator) void {
        for (self.buf) |line| {
            allocator.free(line);
        }
        allocator.free(self.buf);
    }
};

test "Try reading a file." {
    const io = std.testing.io;
    const allocator = std.testing.allocator;
    const ir = try Input.from_file(allocator, io, "testdata/input.txt");
    defer ir.deinit(std.testing.allocator);
    try std.testing.expectEqualStrings("line1", ir.buf[0]);
}

test "Try reading a sample input." {
    const input = [_][]const u8{ "3  4", "43  3" };
    const ir = try Input.from_sample(&input, std.testing.allocator);
    defer ir.deinit(std.testing.allocator);
    try std.testing.expectEqualStrings("3  4", ir.buf[0]);
}

test "Try reading a multiline string input." {
    const input =
        \\line2
        \\line3
    ;
    const ir = try Input.from_string(input, std.testing.allocator);
    defer ir.deinit(std.testing.allocator);
    try std.testing.expectEqualStrings("line2", ir.buf[0]);
    try std.testing.expectEqualStrings("line3", ir.buf[1]);
}
