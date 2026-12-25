const std = @import("std");
const mem = std.mem;
const Allocator = mem.Allocator;
const testing = std.testing;
const tokenize = @import("tokenize.zig");
const Token = tokenize.Token;
const parse = @import("parse.zig");

pub const EvaluationError = error{
    OutOfMemory,
    InvalidCharacter,
    OperandMustBeANumber,
    OperandsMustBeNumbers,
    OperandsMustBeStrings,
    UndefinedVariable,
    EarlyExit,
    NotAFunction,
    WrongArgCount,
};

pub const ValueType = enum {
    nil,
    bool,
    string,
    number,
    native,
    function,
};

fn wrap(comptime function: anytype) Value {
    const Function = @TypeOf(function);
    const Args = std.meta.ArgsTuple(Function);

    const function_info = @typeInfo(Function).@"fn";
    const params = function_info.param_types;
    const return_info = @typeInfo(function_info.return_type.?);

    return .{ .native = struct {
        fn call(args: []const Value) Value {
            const argt: Args = undefined;
            inline for (params, args, argt) |param, s, *t| {
                t.* = switch (param) {
                    .int, .float => s.number,
                    else => unreachable,
                };
            }
            const result = @call(.auto, function, argt);
            return switch (return_info) {
                .int => .{ .number = @floatFromInt(result) },
                .float => .{ .number = result },
                else => unreachable,
            };
        }
    }.call };
}

const Value = union(ValueType) {
    nil: void,
    bool: bool,
    string: []const u8,
    number: f64,
    native: *const fn ([]const Value) Value,
    function: struct { nodes: []const parse.Node, first: *ValueMaps.Node },

    pub fn truthy(value: @This()) bool {
        return switch (value) {
            .nil => false,
            .bool => |b| b,
            .string, .native, .function => true,
            .number => |x| x != 0.0,
        };
    }

    /// Reproduces the output of `{any}` from Zig 0.14, which this interpreter relies on.
    pub fn format(value: @This(), writer: *std.Io.Writer) std.Io.Writer.Error!void {
        try writer.print("{s}{{ .{t} = ", .{ @typeName(@This()), value });
        switch (value) {
            .nil => try writer.writeAll("void"),
            .bool => |b| try writer.print("{}", .{b}),
            .string => |str| {
                try writer.writeAll("{ ");
                for (str, 0..) |c, i| {
                    try writer.print("{d}", .{c});
                    if (i != str.len - 1) try writer.writeAll(", ");
                }
                try writer.writeAll(" }");
            },
            .number => |x| try writer.print("{e}", .{x}),
            .native => |f| try writer.print("{s}@{x}", .{ @typeName(@typeInfo(@TypeOf(f)).pointer.child), @intFromPtr(f) }),
            .function => |f| try writer.print("{s}{{ .nodes = {{ ... }}, .first = {s}@{x} }}", .{ @typeName(@TypeOf(f)), @typeName(ValueMaps.Node), @intFromPtr(f.first) }),
        }
        try writer.writeAll(" }");
    }
};

/// Native `clock()`: natives receive no context, so read the clock through the process-wide `Io`.
fn timestamp() i64 {
    return std.Io.Clock.real.now(std.Io.Threaded.global_single_threaded.io()).toSeconds();
}

const ValueMap = std.StringHashMap(Value);
const ValueMaps = std.SinglyLinkedList;
const Scope = struct {
    node: ValueMaps.Node = .{},
    data: ValueMap,
    /// A closure holds this scope, so it lives until the end of the run.
    captured: bool = false,
};

const StringEntry = struct { buf: []u8, marked: bool = false };

/// Everything which may be shared between values and so cannot be freed when a single
/// scope ends: concatenated strings, and scopes closed over by functions. Entries are
/// reclaimed by `Evaluator.collect` once nothing reachable refers to them. Strings are
/// keyed by address; scopes map to their mark bit.
const Pool = struct {
    strings: std.AutoArrayHashMapUnmanaged(usize, StringEntry) = .empty,
    scopes: std.AutoArrayHashMapUnmanaged(*Scope, bool) = .empty,
    /// Number of Lox function calls in progress; collecting is only safe at depth 0.
    depth: usize = 0,
    threshold: usize = min_threshold,

    const min_threshold = 1024;

    fn count(pool: Pool) usize {
        return pool.strings.count() + pool.scopes.count();
    }

    fn deinit(pool: *Pool, allocator: Allocator) void {
        for (pool.strings.values()) |entry| allocator.free(entry.buf);
        pool.strings.deinit(allocator);
        for (pool.scopes.keys()) |scope| {
            scope.data.deinit();
            allocator.destroy(scope);
        }
        pool.scopes.deinit(allocator);
    }

    fn markValue(pool: *Pool, value: Value) void {
        switch (value) {
            .string => |str| if (pool.strings.getPtr(@intFromPtr(str.ptr))) |entry| {
                entry.marked = true;
            },
            .function => |func| pool.markChain(func.first),
            else => {},
        }
    }

    /// Marks every value reachable from a scope chain. Closure scopes are marked together
    /// with all their ancestors, so reaching a marked one means the rest was visited too.
    fn markChain(pool: *Pool, first: *ValueMaps.Node) void {
        var it: ?*ValueMaps.Node = first;
        while (it) |node| : (it = node.next) {
            const scope: *Scope = @fieldParentPtr("node", node);
            if (scope.captured) {
                const marked = pool.scopes.getPtr(scope).?;
                if (marked.*) return;
                marked.* = true;
            }
            var values = scope.data.valueIterator();
            while (values.next()) |value| pool.markValue(value.*);
        }
    }

    fn sweep(pool: *Pool, allocator: Allocator) void {
        var i: usize = 0;
        while (i < pool.strings.count()) {
            const entry = &pool.strings.values()[i];
            if (entry.marked) {
                entry.marked = false;
                i += 1;
            } else {
                allocator.free(entry.buf);
                pool.strings.swapRemoveAt(i);
            }
        }
        i = 0;
        while (i < pool.scopes.count()) {
            const marked = &pool.scopes.values()[i];
            if (marked.*) {
                marked.* = false;
                i += 1;
            } else {
                const scope = pool.scopes.keys()[i];
                scope.data.deinit();
                allocator.destroy(scope);
                pool.scopes.swapRemoveAt(i);
            }
        }
        pool.threshold = @max(min_threshold, 2 * pool.count());
    }
};

fn scopeData(node: *ValueMaps.Node) *ValueMap {
    const scope: *Scope = @fieldParentPtr("node", node);
    return &scope.data;
}

pub fn Evaluator(comptime WriterType: anytype) type {
    return struct {
        allocator: Allocator,
        source: []const u8,
        tokens: []const Token,
        nodes: []const parse.Node,
        writer: WriterType,
        pool: *Pool,

        const Self = @This();

        pub fn init(
            allocator: Allocator,
            source: []const u8,
            tokens: []const Token,
            nodes: []const parse.Node,
            writer: WriterType,
            pool: *Pool,
        ) Self {
            return .{
                .pool = pool,
                .allocator = allocator,
                .source = source,
                .tokens = tokens,
                .nodes = nodes,
                .writer = writer,
            };
        }

        pub fn createEnv(self: Self) !ValueMaps {
            const globals = try self.createScope();
            try scopeData(globals).put("clock", wrap(timestamp));
            var env = ValueMaps{};
            env.prepend(globals);
            return env;
        }

        fn createScope(self: Self) !*ValueMaps.Node {
            const scope = try self.allocator.create(Scope);
            scope.* = .{ .data = ValueMap.init(self.allocator) };
            return &scope.node;
        }

        inline fn exists(list: ValueMaps, node: *ValueMaps.Node) bool {
            var it = list.first;
            while (it) |n| : (it = n.next) if (n == node) return true;
            return false;
        }

        /// Frees a scope unless a closure holds it, in which case the pool does at the end.
        pub fn destroyScope(self: Self, node: *ValueMaps.Node) void {
            const scope: *Scope = @fieldParentPtr("node", node);
            if (scope.captured) return;
            scope.data.deinit();
            self.allocator.destroy(scope);
        }

        /// A function keeps its defining scope, and through it every enclosing one, alive.
        fn capture(self: Self, first: *ValueMaps.Node) !void {
            var it: ?*ValueMaps.Node = first;
            while (it) |node| : (it = node.next) {
                const scope: *Scope = @fieldParentPtr("node", node);
                if (scope.captured) break; // its ancestors were captured along with it
                try self.pool.scopes.put(self.allocator, scope, false);
                scope.captured = true;
            }
        }

        /// Reclaims unreachable pool entries. Only the scope chain in `env` is a root, so
        /// this must run where no value is held by an expression in progress: between
        /// statements outside any function call.
        fn maybeCollect(self: Self, env: *ValueMaps) void {
            const pool = self.pool;
            if (pool.depth != 0 or pool.count() < pool.threshold) return;
            pool.markChain(env.first.?);
            pool.sweep(self.allocator);
        }

        pub fn evaluate(self: Self, node: usize, env: *ValueMaps) EvaluationError!Value {
            const nodes = self.nodes;
            const token = self.tokens[nodes[node].head.token];
            const slice = token.src;
            return switch (token.tag) {
                .FALSE => .{ .bool = false },
                .NIL => .{ .nil = {} },
                .TRUE => .{ .bool = true },
                .STRING => .{ .string = slice[1 .. slice.len - 1] },
                .NUMBER => .{ .number = try std.fmt.parseFloat(f64, slice) },
                .LEFT_PAREN => try self.evaluate(nodes[node + 1].node, env),
                .MINUS => if (nodes[node].head.count == 1) switch (try self.evaluate(nodes[node + 1].node, env)) {
                    .number => |lhs| .{ .number = -lhs },
                    else => error.OperandMustBeANumber,
                } else switch (try self.evaluate(nodes[node + 1].node, env)) {
                    .number => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .number => |rhs| .{ .number = lhs - rhs },
                        else => error.OperandsMustBeNumbers,
                    },
                    else => error.OperandsMustBeNumbers,
                },
                .PLUS => switch (try self.evaluate(nodes[node + 1].node, env)) {
                    .number => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .number => |rhs| .{ .number = lhs + rhs },
                        else => error.OperandsMustBeNumbers,
                    },
                    .string => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .string => |rhs| blk: {
                            if (lhs.len + rhs.len == 0) break :blk .{ .string = lhs };
                            const str = try self.allocator.alloc(u8, lhs.len + rhs.len);
                            errdefer self.allocator.free(str);
                            try self.pool.strings.put(self.allocator, @intFromPtr(str.ptr), .{ .buf = str });
                            @memcpy(str[0..lhs.len], lhs);
                            @memcpy(str[lhs.len..], rhs);
                            break :blk .{ .string = str };
                        },
                        else => error.OperandsMustBeStrings,
                    },
                    else => unreachable,
                },
                .BANG => .{ .bool = !(try self.evaluate(nodes[node + 1].node, env)).truthy() },
                .STAR => switch (try self.evaluate(nodes[node + 1].node, env)) {
                    .number => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .number => |rhs| .{ .number = lhs * rhs },
                        else => error.OperandsMustBeNumbers,
                    },
                    else => error.OperandsMustBeNumbers,
                },
                .SLASH => switch (try self.evaluate(nodes[node + 1].node, env)) {
                    .number => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .number => |rhs| .{ .number = lhs / rhs },
                        else => error.OperandsMustBeNumbers,
                    },
                    else => error.OperandsMustBeNumbers,
                },
                .LESS => switch (try self.evaluate(nodes[node + 1].node, env)) {
                    .number => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .number => |rhs| .{ .bool = lhs < rhs },
                        else => error.OperandsMustBeNumbers,
                    },
                    .string => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .string => |rhs| .{ .bool = mem.lessThan(u8, lhs, rhs) },
                        else => error.OperandsMustBeStrings,
                    },
                    else => error.OperandsMustBeNumbers,
                },
                .LESS_EQUAL => switch (try self.evaluate(nodes[node + 1].node, env)) {
                    .number => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .number => |rhs| .{ .bool = lhs <= rhs },
                        else => error.OperandsMustBeNumbers,
                    },
                    .string => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .string => |rhs| .{ .bool = !mem.lessThan(u8, rhs, lhs) },
                        else => error.OperandsMustBeStrings,
                    },
                    else => error.OperandsMustBeNumbers,
                },
                .GREATER => switch (try self.evaluate(nodes[node + 1].node, env)) {
                    .number => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .number => |rhs| .{ .bool = lhs > rhs },
                        else => error.OperandsMustBeNumbers,
                    },
                    else => error.OperandsMustBeNumbers,
                },
                .GREATER_EQUAL => switch (try self.evaluate(nodes[node + 1].node, env)) {
                    .number => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .number => |rhs| .{ .bool = lhs >= rhs },
                        else => error.OperandsMustBeNumbers,
                    },
                    .string => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .string => |rhs| .{ .bool = !mem.lessThan(u8, lhs, rhs) },
                        else => error.OperandsMustBeStrings,
                    },
                    else => error.OperandsMustBeNumbers,
                },
                .EQUAL_EQUAL => .{ .bool = switch (try self.evaluate(nodes[node + 1].node, env)) {
                    .number => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .number => |rhs| lhs == rhs,
                        else => false,
                    },
                    .string => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .string => |rhs| mem.eql(u8, lhs, rhs),
                        else => false,
                    },
                    .bool => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .bool => |rhs| lhs == rhs,
                        else => false,
                    },
                    else => false,
                } },
                .BANG_EQUAL => .{ .bool = switch (try self.evaluate(nodes[node + 1].node, env)) {
                    .number => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .number => |rhs| lhs != rhs,
                        else => true,
                    },
                    .string => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .string => |rhs| !mem.eql(u8, lhs, rhs),
                        else => true,
                    },
                    .bool => |lhs| switch (try self.evaluate(nodes[node + 2].node, env)) {
                        .bool => |rhs| lhs != rhs,
                        else => true,
                    },
                    else => true,
                } },
                .PRINT => .{ .nil = {
                    const value = try self.evaluate(nodes[node + 1].node, env);
                    switch (value) {
                        .function => |func| self.writer.print("<fn {s}>", .{self.tokens[func.nodes[0].head.token].src}) catch {},
                        else => self.writer.print("{f}\n", .{value}) catch {},
                    }
                } },
                .SEMICOLON => .{ .nil = {} },
                .RIGHT_BRACE, .EOF => blk: {
                    const index = node + 1;
                    const count = nodes[node].head.count;
                    var value: Value = undefined;
                    for (nodes[index .. index + count]) |arg| {
                        self.maybeCollect(env);
                        value = try self.evaluate(arg.node, env);
                    }
                    break :blk value;
                },
                .VAR => .{ .nil = {
                    try scopeData(env.first.?).put(
                        self.tokens[nodes[node + 1].node].src,
                        switch (nodes[node].head.count) {
                            2 => try self.evaluate(nodes[node + 2].node, env),
                            else => .{ .nil = {} },
                        },
                    );
                } },
                .IDENTIFIER => blk: {
                    var it = env.first;
                    while (it) |n| : (it = n.next) {
                        const scope = scopeData(n).*;
                        if (scope.get(slice)) |value| {
                            break :blk value;
                        } else continue;
                    }
                    std.debug.print(
                        "Undefined variable '{s}'.\n[Line {d}]",
                        .{ slice, token.line(self.source) },
                    );
                    break :blk error.UndefinedVariable;
                },
                .EQUAL => blk: {
                    const lhs = self.tokens[nodes[nodes[node + 1].node].head.token];
                    const key = lhs.src;
                    const val = try self.evaluate(nodes[node + 2].node, env);
                    var it = env.first;
                    // Look up through pointers: `getOrPut` on a copy of the map would insert
                    // the key into every scope it visits and desynchronize the copy's size.
                    while (it) |n| : (it = n.next) {
                        if (scopeData(n).getPtr(key)) |ptr| {
                            ptr.* = val;
                            break :blk val;
                        }
                    }
                    std.debug.print(
                        "Undefined variable '{s}'.\n[Line {d}]",
                        .{ key, lhs.line(self.source) },
                    );
                    break :blk error.UndefinedVariable;
                },
                .LEFT_BRACE => blk: {
                    const scope = try self.createScope();
                    defer self.destroyScope(scope);
                    env.prepend(scope);
                    defer _ = env.popFirst();
                    if (self.evaluate(nodes[node + 1].node, env)) |res| {
                        break :blk res;
                    } else |err| {
                        switch (err) {
                            error.EarlyExit => try scopeData(env.first.?.next.?).put("", scopeData(scope).get("").?),
                            else => {},
                        }
                        break :blk err;
                    }
                },
                .IF => if ((try self.evaluate(nodes[node + 1].node, env)).truthy())
                    try self.evaluate(nodes[node + 2].node, env)
                else if (nodes[node].head.count > 2)
                    try self.evaluate(nodes[node + 3].node, env)
                else
                    .{ .nil = {} },
                .OR => blk: {
                    const lhs = try self.evaluate(nodes[node + 1].node, env);
                    break :blk if (lhs.truthy()) lhs else try self.evaluate(nodes[node + 2].node, env);
                },
                .AND => blk: {
                    const lhs = try self.evaluate(nodes[node + 1].node, env);
                    break :blk if (!lhs.truthy()) lhs else try self.evaluate(nodes[node + 2].node, env);
                },
                .WHILE => .{ .nil = {
                    while (true) {
                        self.maybeCollect(env);
                        if (!(try self.evaluate(nodes[node + 1].node, env)).truthy()) break;
                        _ = try self.evaluate(nodes[node + 2].node, env);
                    }
                } },
                .FOR => .{ .nil = {
                    _ = try self.evaluate(nodes[node + 1].node, env);
                    while (true) {
                        self.maybeCollect(env);
                        if (!(try self.evaluate(nodes[node + 2].node, env)).truthy()) break;
                        _ = try self.evaluate(nodes[node + 3].node, env);
                        _ = try self.evaluate(nodes[node + 4].node, env);
                    }
                } },
                .RIGHT_PAREN => blk: {
                    const index = node + 1;
                    const count = nodes[node].head.count;
                    const args: []Value = try self.allocator.alloc(Value, count);
                    defer self.allocator.free(args);

                    for (nodes[index .. index + count], args) |arg, *value|
                        value.* = try self.evaluate(arg.node, env);

                    switch (args[0]) {
                        .native => |f| break :blk f(args[1..]),
                        .function => |func| {
                            if (args.len != func.nodes.len - 1) {
                                std.debug.print("Expected {d} arguments but got {d}.\n", .{ func.nodes.len - 2, args.len - 1 });
                                break :blk error.WrongArgCount;
                            }
                            const scope = try self.createScope();
                            defer self.destroyScope(scope);
                            var func_env = ValueMaps{ .first = func.first };
                            func_env.prepend(scope);
                            defer _ = func_env.popFirst();
                            for (func.nodes[1..args.len], args[1..]) |param, arg| {
                                try scopeData(scope).put(self.tokens[param.head.token].src, arg);
                            }
                            self.pool.depth += 1;
                            defer self.pool.depth -= 1;
                            if (self.evaluate(func.nodes[args.len].node, &func_env)) |value| {
                                break :blk value;
                            } else |err| break :blk switch (err) {
                                error.EarlyExit => scopeData(scope).get("").?,
                                else => err,
                            };
                        },
                        else => {
                            std.debug.print("Can only call functions and classes.", .{});
                            break :blk error.NotAFunction;
                        },
                    }
                },
                .FUN => .{ .nil = {
                    const first = env.first.?;
                    try self.capture(first);
                    const index = node + 1;
                    const count = nodes[node].head.count;
                    try scopeData(first).put(
                        self.tokens[nodes[index].head.token].src,
                        .{ .function = .{ .nodes = nodes[index .. index + count], .first = first } },
                    );
                } },
                .RETURN => blk: {
                    try scopeData(env.first.?).put("", switch (nodes[node].head.count) {
                        0 => .{ .nil = {} },
                        else => try self.evaluate(nodes[node + 1].node, env),
                    });
                    break :blk error.EarlyExit;
                },
                else => unreachable,
            };
        }
    };
}

pub fn evaluate(allocator: Allocator, source: []const u8, writer: anytype) !Value {
    var pool: Pool = .{};
    defer pool.deinit(allocator);
    return run(allocator, source, writer, &pool);
}

fn run(allocator: Allocator, source: []const u8, writer: anytype, pool: *Pool) !Value {
    const tokens = try tokenize.tokens(allocator, source);
    defer allocator.free(tokens);

    var nodes: parse.Nodes = .empty;
    defer nodes.deinit(allocator);

    const state = try parse.statements(allocator, &nodes, tokens, 0);
    std.debug.assert(state.token == tokens.len - 1);
    const root = state.node.node;
    std.debug.assert(root + 1 + nodes.items[root].head.count == nodes.items.len);

    const evaluator = Evaluator(@TypeOf(writer)).init(
        allocator,
        source,
        tokens,
        nodes.items,
        writer,
        pool,
    );
    var env = try evaluator.createEnv();
    defer evaluator.destroyScope(env.first.?);

    const result = try evaluator.evaluate(state.node.node, &env);
    // The pool is released on return, so hand back a string the caller owns.
    return switch (result) {
        .string => |str| .{ .string = try allocator.dupe(u8, str) },
        else => result,
    };
}

/// Releases a string returned by `evaluate`.
pub fn freeResult(allocator: Allocator, value: Value) void {
    switch (value) {
        .string => |str| allocator.free(str),
        else => {},
    }
}

test "unreachable strings and closures are collected during the run" {
    const allocator = std.testing.allocator;
    var stdout = try std.Io.Writer.Allocating.initCapacity(allocator, 16);
    defer stdout.deinit();

    var pool: Pool = .{};
    defer pool.deinit(allocator);
    const result = try run(allocator,
        \\ var keep = "k" + "k";
        \\ fun make() { var n = 1; fun get() { return n; } return get; }
        \\ var g = make();
        \\ var s = "";
        \\ for (var i = 0; i < 5000; i = i + 1) { s = "a" + "b"; var f = make(); }
        \\ keep == "kk" and g() == 1
    , &stdout.writer, &pool);
    _ = result;
    // Without collection this would hold about 5000 strings and 10000 scopes.
    try std.testing.expect(pool.count() < 4 * Pool.min_threshold);
    try std.testing.expect(pool.strings.count() >= 1);
}

fn helper(allocator: Allocator, source: []const u8) !Value {
    var stdout = try std.Io.Writer.Allocating.initCapacity(allocator, 16);
    defer stdout.deinit();

    return evaluate(allocator, source, &stdout.writer);
}

test evaluate {
    const allocator = std.testing.allocator;
    const cases = [_]struct { source: []const u8, expected: Value }{
        .{ .source = "true", .expected = .{ .bool = true } },
        .{ .source = "!true", .expected = .{ .bool = false } },
        .{ .source = "1 + 1", .expected = .{ .number = 2 } },
        .{ .source = "1 + 2 * 3", .expected = .{ .number = 7 } },
        .{ .source = "2 < 3", .expected = .{ .bool = true } },
        .{ .source =
        \\ "foo" < "bar"
        , .expected = .{ .bool = false } },
        .{ .source = "var a = 1; a", .expected = .{ .number = 1 } },
        .{ .source = "var a; a = 1; a", .expected = .{ .number = 1 } },
        .{ .source = "var a = 0; a = 1; a", .expected = .{ .number = 1 } },
        .{ .source =
        \\ {
        \\   fun sumTo(n) {
        \\     var sum = 0;
        \\     for (var i = 0; i < n; i = i + 1) {
        \\       sum = sum + i;
        \\     }
        \\     return sum;
        \\   }
        \\   sumTo(6);
        \\ }
        , .expected = .{ .number = 15 } },
        .{ .source =
        \\ fun counter() {
        \\   var n = 0;
        \\   fun next() {
        \\     n = n + 1;
        \\     return n;
        \\   }
        \\   return next;
        \\ }
        \\ var a = counter();
        \\ var b = counter();
        \\ a(); a(); b();
        \\ a() * 10 + b()
        , .expected = .{ .number = 32 } },
        .{ .source =
        \\ var x = 1;
        \\ {
        \\   var y = 2;
        \\   { x = x + y; }
        \\ }
        \\ x
        , .expected = .{ .number = 3 } },
        .{ .source =
        \\ var a = 1;
        \\ { var a = 2; }
        \\ a
        , .expected = .{ .number = 1 } },
        .{ .source =
        \\ var a = 1;
        \\ fun f() { var a = 2; { var a = 3; } return a; }
        \\ f() * 10 + a
        , .expected = .{ .number = 21 } },
        // the testing allocator reports anything below which is not released
        .{ .source =
        \\ var s = "";
        \\ for (var i = 0; i < 5; i = i + 1) { s = s + "a"; }
        \\ s == "aaaaa"
        , .expected = .{ .bool = true } },
        .{ .source =
        \\ fun outer() { var n = 1; fun mid() { fun inner() { return n; } return inner; } return mid; }
        \\ outer()()()
        , .expected = .{ .number = 1 } },
    };
    for (cases) |case| {
        const actual = try helper(allocator, case.source);
        defer freeResult(allocator, actual);
        try testing.expect(std.meta.eql(case.expected, actual));
    }
}
