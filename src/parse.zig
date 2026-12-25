const std = @import("std");
const mem = std.mem;
const Allocator = mem.Allocator;
const testing = std.testing;
const tokenize = @import("tokenize.zig");
const Token = tokenize.Token;

const ParseError = error{
    OutOfMemory,
    UnexpectedToken,
};

pub const Node = packed union {
    head: packed struct(u32) { token: u24, count: u8 },
    node: u32,
};
const State = struct { token: u24, node: Node };
pub const Nodes = std.ArrayList(Node);
const Args = std.ArrayList(Node);
const MaxArgs = std.math.maxInt(@FieldType(@FieldType(Node, "head"), "count"));
const Matcher = fn (Allocator, *Nodes, []const Token, u24) ParseError!State;

fn head(token: u24, count: u8) Node {
    return .{ .head = .{ .token = token, .count = count } };
}

fn ref(node: u32) Node {
    return .{ .node = node };
}

fn appendNode(allocator: Allocator, nodes: *Nodes, token: u24, args: []const Node) Allocator.Error!Node {
    const node = Node{ .node = @truncate(nodes.items.len) };
    try nodes.append(allocator, head(token, @truncate(args.len)));
    try nodes.appendSlice(allocator, args);
    return node;
}

pub fn statements(allocator: Allocator, nodes: *Nodes, tokens: []const Token, start: u24) ParseError!State {
    var token = start;
    var buffer: [MaxArgs]Node = undefined;
    var args = Args.initBuffer(buffer[0..]);

    while (true) {
        switch (tokens[token].tag) {
            .RIGHT_BRACE, .EOF => break,
            else => {
                const state = try statement(allocator, nodes, tokens, token);
                args.appendAssumeCapacity(state.node);
                token = state.token + @intFromBool(tokens[state.token].tag == .SEMICOLON);
            },
        }
    }
    return .{
        .token = token,
        .node = try appendNode(allocator, nodes, token, args.items),
    };
}

fn statement(allocator: Allocator, nodes: *Nodes, tokens: []const Token, token: u24) ParseError!State {
    return switch (tokens[token].tag) {
        .PRINT => blk: {
            const next = try expression(allocator, nodes, tokens, token + 1);
            break :blk .{
                .token = next.token,
                .node = try appendNode(allocator, nodes, token, &.{next.node}),
            };
        },
        .VAR => blk: {
            if (tokens[token + 1].tag != .IDENTIFIER)
                break :blk error.UnexpectedToken;

            if (tokens[token + 2].tag == .SEMICOLON)
                break :blk .{
                    .token = token + 2,
                    .node = try appendNode(allocator, nodes, token, &.{head(token + 1, 0)}),
                };

            const next = try expression(allocator, nodes, tokens, token + 3);
            break :blk .{
                .token = next.token,
                .node = try appendNode(allocator, nodes, token, &.{ head(token + 1, 0), next.node }),
            };
        },
        .LEFT_BRACE => blk: {
            const next = try statements(allocator, nodes, tokens, token + 1);
            break :blk if (tokens[next.token].tag != .RIGHT_BRACE)
                error.UnexpectedToken
            else
                .{
                    .token = next.token + 1,
                    // headed by `{` so that the evaluator gives the block its own scope
                    .node = try appendNode(allocator, nodes, token, &.{next.node}),
                };
        },
        .IF => blk: {
            if (tokens[token + 1].tag != .LEFT_PAREN)
                break :blk error.UnexpectedToken;
            const cond = try expression(allocator, nodes, tokens, token + 2);
            if (tokens[cond.token].tag != .RIGHT_PAREN)
                break :blk error.UnexpectedToken;

            const body = try statement(allocator, nodes, tokens, cond.token + 1);
            if (tokens[body.token].tag == .ELSE) {
                const tail = try statement(allocator, nodes, tokens, body.token + 1);
                break :blk .{
                    .token = tail.token,
                    .node = try appendNode(allocator, nodes, token, &.{ cond.node, body.node, tail.node }),
                };
            } else {
                break :blk .{
                    .token = body.token,
                    .node = try appendNode(allocator, nodes, token, &.{ cond.node, body.node }),
                };
            }
        },
        .WHILE => blk: {
            switch (tokens[token + 1].tag) {
                .LEFT_PAREN => {
                    const cond = try expression(allocator, nodes, tokens, token + 2);
                    switch (tokens[cond.token].tag) {
                        .RIGHT_PAREN => {
                            const body = try statement(allocator, nodes, tokens, cond.token + 1);
                            break :blk .{
                                .token = body.token,
                                .node = try appendNode(allocator, nodes, token, &.{ cond.node, body.node }),
                            };
                        },
                        else => break :blk error.UnexpectedToken,
                    }
                },
                else => break :blk error.UnexpectedToken,
            }
        },
        .FOR => blk: {
            if (tokens[token + 1].tag != .LEFT_PAREN)
                break :blk error.UnexpectedToken;

            const init: State = switch (tokens[token + 2].tag) {
                .SEMICOLON => .{
                    .token = token + 2,
                    .node = try appendNode(allocator, nodes, token + 2, &.{}),
                },
                .LEFT_BRACE => break :blk error.UnexpectedToken,
                else => try statement(allocator, nodes, tokens, token + 2),
            };
            if (tokens[init.token].tag != .SEMICOLON)
                break :blk error.UnexpectedToken;

            const cond = try expression(allocator, nodes, tokens, init.token + 1);
            if (tokens[cond.token].tag != .SEMICOLON)
                break :blk error.UnexpectedToken;

            const incr = switch (tokens[cond.token + 1].tag) {
                .RIGHT_PAREN => State{
                    .token = cond.token + 1,
                    .node = try appendNode(allocator, nodes, cond.token, &.{}),
                },
                else => try expression(allocator, nodes, tokens, cond.token + 1),
            };
            if (tokens[incr.token].tag != .RIGHT_PAREN)
                break :blk error.UnexpectedToken;
            const body = try statement(allocator, nodes, tokens, incr.token + 1);
            break :blk .{
                .token = body.token,
                .node = try appendNode(allocator, nodes, token, &.{ init.node, cond.node, body.node, incr.node }),
            };
        },
        .FUN => blk: {
            var index = token + 1;
            var buffer: [MaxArgs]Node = undefined;
            var args = Args.initBuffer(buffer[0..]);

            if (tokens[index].tag != .IDENTIFIER)
                break :blk error.UnexpectedToken;

            args.appendAssumeCapacity(head(index, 0));
            if (tokens[index + 1].tag != .LEFT_PAREN)
                break :blk error.UnexpectedToken;
            index += 2; // skip name and opening paren

            while (true) {
                switch (tokens[index].tag) {
                    .RIGHT_PAREN => break,
                    .IDENTIFIER => {
                        args.appendAssumeCapacity(head(index, 0));
                        index += 1;
                        switch (tokens[index].tag) {
                            .COMMA => index += 1,
                            .RIGHT_PAREN => {},
                            else => break :blk error.UnexpectedToken,
                        }
                    },
                    else => break :blk error.UnexpectedToken,
                }
            }
            if (tokens[index + 1].tag != .LEFT_BRACE)
                break :blk error.UnexpectedToken;

            // the call scope is the body's scope, so the body is not wrapped in a block node
            const body = try statements(allocator, nodes, tokens, index + 2);
            if (tokens[body.token].tag != .RIGHT_BRACE)
                break :blk error.UnexpectedToken;
            args.appendAssumeCapacity(body.node);

            break :blk .{
                .token = body.token + 1,
                .node = try appendNode(allocator, nodes, token, args.items),
            };
        },
        .RETURN => blk: {
            if (tokens[token + 1].tag == .SEMICOLON)
                break :blk .{ .token = token + 1, .node = try appendNode(allocator, nodes, token, &.{}) };

            const result = try expression(allocator, nodes, tokens, token + 1);
            break :blk .{
                .token = result.token,
                .node = try appendNode(allocator, nodes, token, &.{result.node}),
            };
        },
        else => try expression(allocator, nodes, tokens, token),
    };
}

const expression = repeat(equality, &.{ .EQUAL, .OR, .AND });
const equality = repeat(comparison, &.{ .EQUAL_EQUAL, .BANG_EQUAL });
const comparison = repeat(term, &.{ .LESS, .LESS_EQUAL, .GREATER, .GREATER_EQUAL });
const term = repeat(factor, &.{ .MINUS, .PLUS });
const factor = repeat(unary, &.{ .STAR, .SLASH });

/// match child ([tags] child)*
fn repeat(comptime child: Matcher, comptime tags: []const Token.Tag) Matcher {
    return struct {
        pub fn match(allocator: Allocator, nodes: *Nodes, tokens: []const Token, token: u24) ParseError!State {
            var result = try child(allocator, nodes, tokens, token);
            while (inline for (tags) |tag| {
                if (tokens[result.token].tag == tag) break true;
            } else false) {
                const next = try child(allocator, nodes, tokens, result.token + 1);
                result.node = try appendNode(allocator, nodes, result.token, &.{ result.node, next.node });
                result.token = next.token;
            }
            return result;
        }
    }.match;
}

fn unary(allocator: Allocator, nodes: *Nodes, tokens: []const Token, token: u24) ParseError!State {
    return switch (tokens[token].tag) {
        .BANG, .MINUS => blk: {
            const next = try unary(allocator, nodes, tokens, token + 1);
            const node = try appendNode(allocator, nodes, token, &.{next.node});
            break :blk .{ .token = next.token, .node = node };
        },
        else => try call(allocator, nodes, tokens, token),
    };
}

fn call(allocator: Allocator, nodes: *Nodes, tokens: []const Token, token: u24) ParseError!State {
    var result = try primary(allocator, nodes, tokens, token);
    while (tokens[result.token].tag == .LEFT_PAREN)
        result = try finishCall(allocator, nodes, tokens, result);
    return result;
}

fn finishCall(allocator: Allocator, nodes: *Nodes, tokens: []const Token, func: State) ParseError!State {
    var index = func.token + 1;
    var buffer: [MaxArgs]Node = undefined;
    var args = Args.initBuffer(buffer[0..]);

    args.appendAssumeCapacity(func.node);
    while (tokens[index].tag != .RIGHT_PAREN) {
        const state = try expression(allocator, nodes, tokens, index);
        args.appendAssumeCapacity(state.node);
        index = state.token + @intFromBool(tokens[state.token].tag == .COMMA);
    }
    return .{
        .token = index + 1,
        .node = try appendNode(allocator, nodes, index, args.items),
    };
}

fn primary(allocator: Allocator, nodes: *Nodes, tokens: []const Token, token: u24) ParseError!State {
    return switch (tokens[token].tag) {
        .NIL, .FALSE, .TRUE, .NUMBER, .STRING, .IDENTIFIER => .{
            .token = token + 1,
            .node = try appendNode(allocator, nodes, token, &.{}),
        },
        .LEFT_PAREN => blk: {
            const state = try expression(allocator, nodes, tokens, token + 1);
            break :blk switch (tokens[state.token].tag) {
                .RIGHT_PAREN => .{ .token = state.token + 1, .node = state.node },
                else => error.UnexpectedToken,
            };
        },
        else => error.UnexpectedToken,
    };
}

fn helper(allocator: Allocator, buffer: []const u8) ![]const Node {
    const tokens = try tokenize.tokens(allocator, buffer);
    defer allocator.free(tokens);

    var nodes: Nodes = .empty;
    defer nodes.deinit(allocator);

    const state = try statements(allocator, &nodes, tokens, 0);
    std.debug.assert(tokens[state.token].tag == .EOF);
    const root = state.node.node;
    std.debug.assert(root + 1 + nodes.items[root].head.count == nodes.items.len);

    return nodes.toOwnedSlice(allocator);
}

test statements {
    const allocator = testing.allocator;

    const cases = [_]struct { buffer: []const u8, expected: []const Node }{
        .{ .buffer = "true", .expected = &.{
            head(0, 0),
            head(1, 1),
            ref(0),
        } },
        .{ .buffer = "a = b", .expected = &.{
            head(0, 0),
            head(2, 0),
            head(1, 2),
            ref(0),
            ref(1),
            head(3, 1),
            ref(2),
        } },
        .{ .buffer = "a + b", .expected = &.{
            head(0, 0),
            head(2, 0),
            head(1, 2),
            ref(0),
            ref(1),
            head(3, 1),
            ref(2),
        } },
        .{ .buffer = "a + b * c", .expected = &.{
            head(0, 0),
            head(2, 0),
            head(4, 0),
            head(3, 2),
            ref(1),
            ref(2),
            head(1, 2),
            ref(0),
            ref(3),
            head(5, 1),
            ref(6),
        } },
        .{ .buffer = "var a;", .expected = &.{
            head(0, 1),
            ref(1),
            head(3, 1),
            ref(0),
        } },
        .{ .buffer = "var a = 0;", .expected = &.{
            head(3, 0),
            head(0, 2),
            ref(1),
            ref(0),
            head(5, 1),
            ref(1),
        } },
        .{ .buffer = "var a; a = 1", .expected = &.{
            head(0, 1),
            ref(1),
            head(3, 0),
            head(5, 0),
            head(4, 2),
            ref(2),
            ref(3),
            head(6, 2),
            ref(0),
            ref(4),
        } },
        .{ .buffer = "var a = 0; a = 1", .expected = &.{
            head(3, 0),
            head(0, 2),
            ref(1),
            ref(0),
            head(5, 0),
            head(7, 0),
            head(6, 2),
            ref(4),
            ref(5),
            head(8, 2),
            ref(1),
            ref(6),
        } },
    };
    inline for (cases) |case| {
        const actual = try helper(allocator, case.buffer);
        defer allocator.free(actual);
        try testing.expectEqualStrings(mem.sliceAsBytes(case.expected), mem.sliceAsBytes(actual));
    }
}
