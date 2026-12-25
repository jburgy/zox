const std = @import("std");
const testing = std.testing;
const evaluate = @import("evaluate.zig").evaluate;
const freeResult = @import("evaluate.zig").freeResult;

pub fn main(init: std.process.Init) !u8 {
    const io = init.io;
    var gpa: std.heap.DebugAllocator(.{}) = .init;
    defer std.debug.assert(gpa.deinit() == .ok);
    const allocator = gpa.allocator();

    const args = try init.minimal.args.toSlice(init.arena.allocator());

    // Unbuffered, so output is not lost if the interpreter crashes.
    var stdout_writer = std.Io.File.stdout().writer(io, &.{});
    const stdout = &stdout_writer.interface;

    if (args.len < 2) {
        std.debug.print("Usage: ./your_program.sh <filename>\n", .{});
        std.process.exit(1);
    }

    const file_contents = try std.Io.Dir.cwd().readFileAlloc(
        io,
        args[1],
        allocator,
        .unlimited,
    );
    defer allocator.free(file_contents);

    var status: u8 = 0;
    if (file_contents.len == 0) return status;

    if (evaluate(allocator, file_contents, stdout)) |value| {
        defer freeResult(allocator, value);
        try stdout.print("{f}", .{value});
    } else |err| {
        status = 70;
        switch (err) {
            error.UnexpectedToken => {
                status = 65;
            },
            error.OperandMustBeANumber => std.debug.print("Operand must be a number.", .{}),
            error.OperandsMustBeNumbers => std.debug.print("Operands must be numbers.", .{}),
            error.OperandsMustBeStrings => std.debug.print("Operands must be strings.", .{}),
            else => {},
        }
    }
    return status;
}

test "recursion" {
    const source =
        \\fun fib(n) {
        \\  if (n < 2) return n;
        \\  return fib(n - 2) + fib(n - 1);
        \\}
        \\fib(19);
    ;

    var stdout = std.Io.Writer.Discarding.init(&.{});
    try testing.expect(switch (try evaluate(testing.allocator, source, &stdout.writer)) {
        .number => |num| num == 4181,
        else => false,
    });
}

test {
    testing.refAllDecls(@This());
}
