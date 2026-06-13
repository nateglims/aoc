// I don't really have regex so...
const token = @import("token.zig");
const std = @import("std");

const startsWith = std.mem.startsWith;
const Token = token.Token;
const TokenType = token.TokenType;

pub fn lexer(input: []const u8, allocator: std.mem.Allocator) Lexer {
    return .{
        .input = input,
        .idx = 0,
        .state = Lexer.LexerState.LexGarbage,
        .allocator = allocator,
    };
}

const Lexer = struct {
    input: []const u8,
    idx: usize,
    state: ?LexerState,
    allocator: std.mem.Allocator,

    const Self = @This();

    // What I want is this
    // const LexerStateFn = fn (*Self) ?LexerStateFn;

    pub const LexerState = enum(usize) {
        LexGarbage = 0,
        LexMux = 1,
    };

    const LexerStateFn = fn (*Self) ?LexerState;

    fn lexGarbage(self: *Self) ?LexerState {
        const start = self.idx;
        while (!std.mem.startsWith(u8, "mem", self.input[self.idx])) {
            self.idx += 1;
        }

        self.emit(.{ .start = start, .tokenType = TokenType.Garbage });
        return LexerState.LexMux;
    }

    fn lexMux(self: *Self) ?LexerState {
        _ = self;
    }

    const stateTable = []LexerStateFn{
        lexGarbage,
    };

    fn emit(self: *Self, tok: Token) void {
        _ = tok;
        _ = self;
    }

    fn peek(self: *Self) u8 {
        return self.input[self.idx];
    }

    fn run(self: *Self) void {
        while (self.state) |state| {
                self.state = self.stateTable[state]();
        }
    }
};

test "Lexer scans mul" {
    const input = "mul(";

    var lex = lexer(input, std.testing.allocator);
    lex.run();
}
