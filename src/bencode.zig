const std = @import("std");
const assert = std.debug.assert;
const mem = std.mem;
const meta = std.meta;
const math = std.math;
const Type = std.lang.Type;
const print = std.debug.print;
const Reader = std.Io.Reader;
const Writer = std.Io.Writer;
const Allocator = mem.Allocator;
const Arena = std.heap.ArenaAllocator;
const expect = std.testing.expect;
const Io = std.Io;

pub const Error = error{
    MalformedBuffer,
    Empty,
    UnexpectedSign,
    NotSupported,
    LeadingZero,
    MissingColon,
    StringWrongLen,
    InvalidCharacter,
    OutOfBounds,
    NonExhaustiveEnum,
    InvalidEnum,
    UnsortedKeys,
    DuplicateKey,
    MissingField,
    ReachedRecursionLimit,
};

var recursion_i: u8 = 0;
pub var RECURSION_LIMIT: u8 = 64;

/// Get the size that a value have when encoded.
fn size_of(comptime value: anytype) !usize {
    comptime return switch (@typeInfo(@TypeOf(value))) {
        inline .int => {
            var buf_len = 2 + get_num_digits(@abs(value));
            if (value < 0) {
                buf_len += 1;
            }
            return buf_len;
        },
        inline .@"enum" => size_of(@backingInt(value)),
        inline .@"struct" => |stru| {
            var count: usize = 2;
            for (stru.field_types) |t| {
                count += try size_of(t);
            }
            for (stru.field_names) |names| {
                for (names) |name| {
                    count += try size_of(name);
                }
            }
            return count;
        },
        inline .array => |arr| {
            // string
            if (arr.child == u8) {
                return get_num_digits(arr.len) + 1 + arr.len;
            }
            // list
            var count: usize = 2;
            for (value) |v| {
                count += try size_of(v);
            }
            return count;
        },
        inline .pointer => |p| {
            if (p.child == u8) return get_num_digits(value.len) + 1 + value.len;
            return switch (@typeInfo(p.child)) {
                inline .array => |arr| {
                    return get_num_digits(arr.len) + 1 + arr.len;
                },
                inline .int => {
                    // string [:0]u8 []u8
                    if (p.child == u8) {
                        return get_num_digits(value.len) + 1 + value.len;
                    }
                    // list
                    var count: usize = 2;
                    for (value) |v| {
                        count += try size_of(v);
                    }
                    return count;
                },
                else => Error.NotSupported,
            };
        },
        inline else => Error.NotSupported,
    };
}

pub fn encode(comptime value: anytype, w: *Writer) !void {
    return switch (@typeInfo(@TypeOf(value))) {
        inline .int => try encode_int(value, w),
        inline .@"enum" => try encode_int(@backingInt(value), w),
        inline .@"struct" => try encode_dict(value, w),
        inline .@"union" => try encode_union(value, w),
        inline .array => |arr| {
            // [32]u8 = string [:0]u8 = string
            if (arr.child == u8) return try encode_str(&value, w);
            // [12]u32 [8]Dict
            return try encode_list(&value, w);
        },
        inline .pointer => |p| {
            // []u8
            if (p.child == u8) return try encode_str(&value.*, w);

            return switch (@typeInfo(p.child)) {
                inline .array => |arr| {
                    if (arr.child == u8) return try encode_str(&value.*, w);
                    return try encode_list(&value.*, w);
                },
                inline .int => |int| {
                    if (int.bits == u8) return try encode_str(value, w);
                    return try encode_list(value, w);
                },
                else => Error.NotSupported,
            };
        },
        inline else => Error.NotSupported,
    };
}

fn decode(comptime T: type, r: *Reader, arena: *Arena) !*T {
    return switch (@typeInfo(T)) {
        inline .int => try decode_int(T, r, arena),
        inline .@"enum" => |en| {
            if (en.mode == .nonexhaustive) return Error.NonExhaustiveEnum;
            const val = try arena.allocator().create(T);
            val.* = @fromBackingInt((try decode_int(en.tag_type, r, arena)).*);
            return val;
        },
        inline .@"struct" => try decode_dict(T, r, arena),
        inline .@"union" => try decode_union_struct(T, r, arena),
        inline .array => |arr| {
            if (arr.sentinel() != null) return Error.NotSupported;
            // [32]u8 = string [:0]u8 = string
            if (arr.child == u8) return try decode_str_arr(arr, r, arena);
            // [12]u32 [8]Dict
            // return decode_list(arr.child, r, arena);
            return Error.NotSupported;
        },
        inline .pointer => |p| {
            // []u8
            if (p.child == u8) return try decode_str(r, arena);
            // *T or []T or [][]u8 or [][]Dict
            return switch (@typeInfo(p.child)) {
                // [][32]u8
                inline .array => |arr| {
                    if (arr.child == u8) return try decode_str(r, arena);
                    return try decode_list(arr.child, r, arena);
                },
                // [*]u8
                inline .int => |int| {
                    if (int.bits == u8) return try decode_str(r, arena);
                    return Error.NotSupported;
                },
                // [][]u8
                inline .pointer => |ptr| {
                    if (ptr.size != .slice) return Error.NotSupported;
                    return try decode_list(p.child, r, arena);
                },
                // []File
                else => return try decode_list(p.child, r, arena),
            };
        },
        inline else => Error.NotSupported,
    };
}

fn encode_list(comptime value: anytype, w: *Writer) !void {
    try bump_recursion();
    defer dec_recursion();
    try w.writeByte('l');
    inline for (value) |f| {
        try encode(f, w);
    }
    try w.writeByte('e');
}

fn encode_union(comptime u: anytype, w: *Writer) !void {
    try bump_recursion();
    defer dec_recursion();

    try w.writeByte('d');

    const name = @tagName(u);
    const payload = @field(u, name);

    try encode_str(name, w);
    try encode(payload, w);

    try w.writeByte('e');
}

fn encode_dict(comptime value: anytype, w: *Writer) !void {
    try bump_recursion();
    defer dec_recursion();

    const Struct = @typeInfo(@TypeOf(value)).@"struct";
    try w.writeByte('d');

    comptime var sorted: [Struct.field_names.len][]const u8 = undefined;
    comptime @memcpy(&sorted, Struct.field_names);
    comptime mem.sortUnstable([]const u8, &sorted, {}, struct {
        // alphabetically
        fn sort(_: void, lhs: []const u8, rhs: []const u8) bool {
            return mem.order(u8, lhs, rhs) == .lt;
        }
    }.sort);

    inline for (sorted) |name| {
        try encode_str(name, w);
        try encode(@field(value, name), w);
    }
    try w.writeByte('e');
}

fn encode_str(value: []const u8, w: *Writer) !void {
    try w.printIntAny(value.len, 10, .lower, .{});
    try w.writeByte(':');
    try w.writeAll(value);
}

fn encode_int(value: anytype, w: *Writer) !void {
    try w.writeByte('i');
    try w.printIntAny(value, 10, .lower, .{});
    try w.writeByte('e');
}

fn decode_union(comptime T: type, r: *Reader, arena: *Arena, key: []u8) !*T {
    const my_union: *T = try arena.allocator().create(T);
    const tag_ = meta.stringToEnum(meta.Tag(T), key);
    if (tag_) |tag__| {
        switch (tag__) {
            inline else => |tag| {
                const tag_type = @FieldType(T, @tagName(tag));
                my_union.* = @unionInit(
                    T,
                    @tagName(tag),
                    (try decode(tag_type, r, arena)).*,
                );
                return my_union;
            },
        }
    }
    return Error.MissingField;
}

fn decode_union_struct(comptime T: type, r: *Reader, arena: *Arena) !*T {
    try bump_recursion();
    defer dec_recursion();

    if (r.seek >= r.buffer.len or r.buffer[r.seek] != 'd')
        return Error.MalformedBuffer;

    const U = @typeInfo(T).@"union";

    // cursor at d3:foo
    //           ^
    _ = try r.takeByte();
    // cursor at d3:foo
    //            ^

    const key = (try decode_str(r, arena)).*;
    // cursor at d3:foo
    //             ^

    // advance into the value's first byte
    _ = try r.takeByte();
    // cursor at d3:foo
    //              ^

    var found = false;
    var val: *T = undefined;
    inline for (U.field_names) |n| {
        // the key is a field of the struct `T`
        if (mem.eql(u8, n, key)) {
            val = try decode_union(T, r, arena, key);
            found = true;
            break;
        }
    }

    // the key str didn't correspond to any key in the given struct `T`
    if (!found) {
        try skip_value(r);
        if (r.seek + 1 >= r.buffer.len) return Error.MalformedBuffer;
    }

    // advance to next key's first byte, or to the dict's 'e'
    // cursor at 3:foo
    //           ^
    if (try r.peekByte() != 'e') return Error.MalformedBuffer;
    return val;
}

/// Dicts are encoded as `d<str><val>e`.
/// For example: `d3:fooi2ee`.
fn decode_dict(comptime T: type, r: *Reader, arena: *Arena) !*T {
    try bump_recursion();
    defer dec_recursion();

    if (r.seek >= r.buffer.len or r.buffer[r.seek] != 'd')
        return Error.MalformedBuffer;

    var dict: *T = try arena.allocator().create(T);
    var seen: std.EnumSet(std.meta.FieldEnum(T)) = .empty;
    const S = @typeInfo(T).@"struct";
    const F = meta.FieldEnum(T);
    var prev_key: ?[]const u8 = null;

    // cursor at d3:foo
    //           ^
    r.toss(1);
    // cursor at d3:foo
    //            ^

    while (r.buffer[r.seek] != 'e') {
        const key = (try decode_str(r, arena)).*;
        // cursor at d3:foo
        //             ^

        // advance into the value's first byte
        r.toss(1);
        // cursor at d3:foo
        //              ^

        if (prev_key) |pk| {
            // compare order of the current key and previous key
            switch (mem.order(u8, pk, key)) {
                .lt => {}, // sorted
                .eq => return Error.DuplicateKey,
                .gt => return Error.UnsortedKeys,
            }
        }
        prev_key = key;

        var found = false;
        inline for (S.field_names, S.field_types) |n, t| {
            if (!seen.contains(@field(F, n))) {
                if (@typeInfo(t) == .@"union") {
                    @field(dict, n) = (try decode_union(t, r, arena, key)).*;
                    seen.insert(@field(F, n));
                    found = true;
                    break;
                }

                // the key is a field of the struct `T`
                if (mem.eql(u8, n, key)) {
                    @field(dict, n) = (try decode(t, r, arena)).*;
                    seen.insert(@field(F, n));
                    found = true;
                    break;
                }
            }
        }

        // the key str didn't correspond to any key in the given struct `T`
        if (!found) {
            try skip_value(r);
            if (r.seek + 1 >= r.buffer.len) return Error.MalformedBuffer;
        }

        // advance to next key's first byte, or to the dict's 'e'
        // cursor at 3:foo
        //           ^
        r.toss(1);
    } // end while (r.buffer[r.seek] != 'e')

    if (try r.peekByte() != 'e') return Error.MalformedBuffer;
    if (seen.count() != S.field_names.len) return Error.MissingField;
    return dict;
}

fn skip_value(r: *Reader) !void {
    switch (r.buffer[r.seek]) {
        'i' => {
            while (r.seek < r.buffer.len and r.buffer[r.seek] != 'e') r.toss(1);
            if (r.seek >= r.buffer.len) return Error.MalformedBuffer;
        },
        'l', 'd' => {
            r.toss(1);
            while (r.seek < r.buffer.len and r.buffer[r.seek] != 'e') {
                try skip_value(r);
                if (r.seek + 1 >= r.buffer.len) return Error.MalformedBuffer;
                r.toss(1);
            }
            if (r.seek >= r.buffer.len) return Error.MalformedBuffer;
        },
        '0'...'9' => _ = try decode_str_zc(r),
        else => return Error.InvalidCharacter,
    }
}

/// Lists are encoded as `l<elements>e`.
/// For example: `l3:foo:bare`.
fn decode_list(comptime Child: type, r: *Reader, arena: *Arena) !*[]Child {
    try bump_recursion();
    defer dec_recursion();

    const data = r.buffer[r.seek..];

    if (data.len < 2 or data[0] != 'l') {
        return Error.MalformedBuffer;
    }

    var arr = try std.ArrayList(Child).initCapacity(arena.allocator(), 0);

    if (data[1] == 'e') {
        r.toss(1);
        return &arr.items;
    }

    var i: usize = 0;
    while (true) : (i += 1) {
        // skip the last byte of the prev structure and
        // enter the current one
        _ = try r.peekByte();
        r.toss(1);
        if (r.peekByte()) |peeked| {
            if (peeked == 'e') {
                return &arr.items;
            }
        } else |err| {
            return err;
        }
        try arr.append(arena.allocator(), (try decode(Child, r, arena)).*);
    }

    _ = try r.peekByte();
    r.toss(1);
    if (r.buffer[r.seek] != 'e') {
        return Error.MalformedBuffer;
    }
    return &arr.items;
}

fn decode_str(r: *Reader, arena: *Arena) !*[]u8 {
    const zc_ptr = (try decode_str_zc(r)).*;
    const str_ptr = try arena.allocator().alloc(u8, zc_ptr.len);
    @memcpy(str_ptr, zc_ptr);
    return @constCast(&str_ptr);
}

/// Zero-copy string decoding, just return a slice into `r`.
fn decode_str_zc(r: *Reader) !*[]u8 {
    const colon = mem.findScalar(
        u8,
        r.buffer[r.seek..],
        ':',
    ) orelse return Error.MissingColon;
    if (colon == 0) return Error.MalformedBuffer;
    const len = try std.fmt.parseInt(usize, r.buffer[r.seek..][0..colon], 10);
    const data_start = r.seek + colon + 1;
    if (data_start + len > r.buffer.len) return Error.MalformedBuffer;
    r.toss(colon + len);
    return @constCast(&r.buffer[data_start .. data_start + len]);
}

/// Decode a byte str, encoded as `<length>:<contents>`.
/// `<length>` is specified in bytes, not characters.
/// For example: `6:italia`.
fn decode_str_arr(comptime Arr: Type.Array, r: *Reader, arena: *Arena) !*[Arr.len]u8 {
    const colon = mem.find(
        u8,
        r.buffer[r.seek..],
        ":",
    ) orelse return Error.MissingColon;
    const len_slice = r.buffer[r.seek .. r.seek + colon];
    const len = try std.fmt.parseInt(usize, len_slice, 10);
    if (len != Arr.len) {
        return Error.StringWrongLen;
    }
    const start = r.seek + colon + 1;
    if (start + len > r.buffer.len) {
        return Error.MalformedBuffer;
    }
    const str = r.buffer[start..][0..len];
    r.toss(colon + len);
    // var arr: [Arr.len]u8 = undefined;
    const arr: *[Arr.len]u8 = try arena.allocator().create([Arr.len]u8);
    @memcpy(arr, str);
    return arr;
}

/// Decode an integer, encoded as `i<base10 integer>e`.
/// For example: `i123e`
fn decode_int(comptime T: type, r: *Reader, arena: *Arena) !*T {
    if (r.buffer[r.seek..].len < 3) {
        return Error.MalformedBuffer;
    }

    const Int = @typeInfo(T).int;
    const U = @Int(.unsigned, Int.bits);

    const result: *U = try arena.allocator().create(U);
    result.* = 0;
    var seen_digit = false;
    var leading_zero = false;
    var negate = false;

    sw: switch (r.buffer[r.seek]) {
        'i' => {
            r.toss(1);
            continue :sw r.buffer[r.seek];
        },
        '0' => {
            if (leading_zero) return Error.LeadingZero;
            if (negate and !seen_digit) return Error.LeadingZero;
            if (!seen_digit) leading_zero = true;
            seen_digit = true;
            result.* = try math.mul(U, result.*, 10);
            if (r.seek + 1 == r.buffer.len) return Error.OutOfBounds;
            r.toss(1);
            continue :sw r.buffer[r.seek];
        },
        '1'...'9' => |c| {
            if (leading_zero) return Error.LeadingZero;
            seen_digit = true;
            result.* = try math.mul(U, result.*, 10);
            result.* = try math.add(U, result.*, c - '0');
            if (r.seek + 1 == r.buffer.len) return Error.OutOfBounds;
            r.toss(1);
            continue :sw r.buffer[r.seek];
        },
        '-' => {
            if (Int.signedness == .unsigned) return Error.UnexpectedSign;
            negate = true;
            if (r.seek + 1 == r.buffer.len) return Error.OutOfBounds;
            r.toss(1);
            continue :sw r.buffer[r.seek];
        },
        'e' => break :sw,
        else => return Error.InvalidCharacter,
    }

    if (Int.signedness == .signed) {
        const signed: *T = try arena.allocator().create(T);
        if (!negate) {
            signed.* = @intCast(result.*);
            return signed;
        }
        const is_limit = result.* == @abs(math.minInt(T));
        if (is_limit) {
            result.* = result.* - 1;
        }
        signed.* = try math.negateCast(@as(T, @intCast(result.*)));
        if (is_limit) {
            signed.* = signed.* - 1;
        }
        return signed;
    }

    const final: *T = try arena.allocator().create(T);
    final.* = @intCast(result.*);
    return final;
}

/// Return the number of digits of a number.
/// Example:
/// ```zig
/// const n = get_enc_size(123);
/// try std.testing.expect(n == 3);
/// ```
fn get_num_digits(comptime n: usize) usize {
    if (n == 0) return 1;
    var enc_size: usize = 0;
    var v = n;
    while (v > 0) {
        enc_size += 1;
        v = @divTrunc(v, 10);
    }
    return enc_size;
}

fn bump_recursion() !void {
    if (recursion_i == RECURSION_LIMIT) {
        return Error.ReachedRecursionLimit;
    }
    recursion_i = math.add(@TypeOf(recursion_i), recursion_i, 1) catch {
        recursion_i = 0;
        return error.Overflow;
    };
}

fn dec_recursion() void {
    if (recursion_i > 0) recursion_i -= 1;
}

// ------
// encode
// ------

test "encode_dict" {
    const v = struct {
        foo: u8 = 3,
        bar: u32 = 321,
        zip: [7]u8 = .{ 'a', 'v', 'o', 'c', 'a', 'd', 'o' },
    };
    var buffer: [34]u8 = undefined;
    var w = Writer.fixed(&buffer);
    try encode(v{}, &w);
    try expect(mem.eql(u8, &buffer, "d3:bari321e3:fooi3e3:zip7:avocadoe"));
}

test "encode_list_1" {
    const v = [2]u32{ 0, 2 };
    var buffer: [try size_of(v)]u8 = undefined;
    try expect(buffer.len == 8);
    var w = Writer.fixed(&buffer);
    try encode(v, &w);
    try expect(mem.eql(u8, &buffer, "li0ei2ee"));
}

test "encode_list_2" {
    const v = [2]i8{ 0, 2 };
    var buffer: [try size_of(v)]u8 = undefined;
    try expect(buffer.len == 8);
    var w = Writer.fixed(&buffer);
    try encode(v, &w);
    try expect(mem.eql(u8, &buffer, "li0ei2ee"));
}

test "encode_list_3" {
    const v = [4]i8{ 'w', 'i', 'l', 'l' };
    var buffer: [try size_of(v)]u8 = undefined;
    try expect(buffer.len == 22);
    var w = Writer.fixed(&buffer);
    try encode(v, &w);
    try expect(mem.eql(u8, &buffer, "li119ei105ei108ei108ee"));
}

test "encode_list_4" {
    const v = [4]u32{ 119, 105, 108, 108 };
    var buffer: [try size_of(v)]u8 = undefined;
    try expect(buffer.len == 22);
    var w = Writer.fixed(&buffer);
    try encode(v, &w);
    try expect(mem.eql(u8, &buffer, "li119ei105ei108ei108ee"));
}

test "encode_str_1" {
    const v = "avocado";
    var buffer: [9]u8 = undefined;
    try expect(buffer.len == 9);
    var w = Writer.fixed(&buffer);
    try encode(v, &w);
    try expect(mem.eql(u8, &buffer, "7:avocado"));
}

test "encode_str_2" {
    const v = "iwillhave11";
    var buffer: [try size_of(v)]u8 = undefined;
    try expect(buffer.len == 14);
    var w = Writer.fixed(&buffer);
    try encode(v, &w);
    try expect(mem.eql(u8, &buffer, "11:iwillhave11"));
}

test "encode_enum" {
    const MyEnum = enum(u8) {
        Core,
        ExtHandshake,
        Metainfo,
    };
    const v = MyEnum.ExtHandshake;
    var buffer: [try size_of(MyEnum.ExtHandshake)]u8 = undefined;
    try expect(buffer.len == 3);
    var w = Writer.fixed(&buffer);
    try encode(v, &w);
    try expect(mem.eql(u8, &buffer, "i1e"));
}

test "encode_int" {
    const v: u8 = 255;
    var buffer: [try size_of(v)]u8 = undefined;
    try expect(buffer.len == 5);
    var w = Writer.fixed(&buffer);
    try encode(v, &w);
    try expect(mem.eql(u8, &buffer, "i255e"));
}

test "encode_int_2" {
    const v: i8 = 30;
    var buffer: [try size_of(v)]u8 = undefined;
    var w = Writer.fixed(&buffer);
    try expect(buffer.len == 4);
    try encode(v, &w);
    try expect(mem.eql(u8, &buffer, "i30e"));
}

test "encode_int_3" {
    const v: i8 = -30;
    var buffer: [try size_of(v)]u8 = undefined;
    try expect(buffer.len == 5);
    var w = Writer.fixed(&buffer);
    try encode(v, &w);
    try expect(mem.eql(u8, &buffer, "i-30e"));
}

test "encode_union" {
    const Tag = enum(u1) { a, b };
    const U = union(Tag) {
        a: u8,
        b: *const [5:0]u8,
    };
    var buffer: [30]u8 = undefined;
    var w = Writer.fixed(&buffer);
    {
        const v = U{ .a = 2 };
        try encode(v, &w);
        try expect(mem.eql(u8, w.buffered(), "d1:ai2ee"));
    }
    w.end = 0;
    {
        const v = U{ .b = "abcde" };
        try encode(v, &w);
        try expect(mem.eql(u8, w.buffered(), "d1:b5:abcdee"));
    }
}

// ------
// decode
// ------

test "decode_enum_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const MyEnum = enum(u8) {
        Core,
        ExtHandshake,
        Metainfo,
    };
    const encoded = "i1e";
    var r = Reader.fixed(encoded);
    const num = try decode(MyEnum, &r, &arena);
    try expect(num.* == .ExtHandshake);
    try expect(r.seek == encoded.len - 1);
}

test "decode_dict_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const MyDict = struct {
        foo: u8,
    };
    const encoded = "d3:fooi3ee";
    var r = Reader.fixed(encoded);
    const s = try decode(MyDict, &r, &arena);
    try expect(s.foo == 3);
    try expect(r.seek == encoded.len - 1);
}

test "decode_dict_2" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const MyDict = struct {
        foo: u8,
        ber: u32,
        zip: [7]u8,
    };
    const encoded = "d3:beri321e3:fooi3e3:zip7:avocadoe";
    var r = Reader.fixed(encoded);
    const s = try decode(MyDict, &r, &arena);
    try expect(s.foo == 3);
    try expect(s.ber == 321);
    try expect(mem.eql(u8, &s.zip, "avocado"));
    try expect(r.seek == encoded.len - 1);
}

test "decode_dict_unsorted_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const MyDict = struct {
        foo: u8,
        bar: u32,
        zip: [7]u8,
    };
    const encoded = "d3:fooi3e3:bari321e3:zip7:avocadoe";
    var r = Reader.fixed(encoded);
    const err = decode(MyDict, &r, &arena);
    try expect(err == Error.UnsortedKeys);
}

test "decode_dict_dupe_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const MyDict = struct {
        foo: u8,
        bar: u32,
        zip: [7]u8,
    };
    const encoded = "d3:bari321e3:bari321e3:fooi3e3:zip7:avocadoe";
    var r = Reader.fixed(encoded);
    const err = decode(MyDict, &r, &arena);
    try expect(err == Error.DuplicateKey);
}

test "decode_dict_missing_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const MyDict = struct {
        foo: u8,
        bar: u32,
        zip: [7]u8,
    };
    const encoded = "d3:bari321e3:fooi3ee";
    var r = Reader.fixed(encoded);
    const err = decode(MyDict, &r, &arena);
    try expect(err == Error.MissingField);
}

test "decode_dict_empty_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const MyDict = struct {
        foo: u8,
        bar: u32,
        zip: [7]u8,
    };
    const encoded = "de";
    var r = Reader.fixed(encoded);
    const decoded = decode(MyDict, &r, &arena);
    try expect(decoded == Error.MissingField);
}

test "decode_dict_empty_2" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const MyDict = struct {};
    const encoded = "de";
    var r = Reader.fixed(encoded);
    _ = (try decode(MyDict, &r, &arena)).*;
    try expect(r.seek == encoded.len - 1);
}

// Ignore unknown keys as long as they are sorted and unique
test "decode_dict_ignore_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const MyDict = struct {
        foo: u8,
    };
    const encoded = "d3:bari321e3:fooi3ee";
    var r = Reader.fixed(encoded);
    const s = try decode(MyDict, &r, &arena);
    try expect(s.foo == 3);
    try expect(r.seek == encoded.len - 1);
}

test "decode_dict_ignore_2" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const MyDict = struct {
        foo: u8,
    };
    // nested = d3:eeed1:ei7eee
    // bar, foo, nested
    const encoded = "d3:bari321e3:fooi3e6:nestedd3:eeed1:ei7eeee";
    var r = Reader.fixed(encoded);
    const s = try decode(MyDict, &r, &arena);
    try expect(s.foo == 3);
    try expect(r.seek == encoded.len - 1);
}

// Enforce uniqueness and sortedness even for unknown keys
// Can't ignore this because the unknown key is duplicated
test "decode_dict_ignore_3" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const MyDict = struct {
        foo: u8,
    };
    // nested = d3:eeed1:ei7eee
    // bar, nested, foo
    const encoded = "d3:bari321e6:nestedd3:eeed1:ei7eee3:fooi3ee";
    var r = Reader.fixed(encoded);
    const err = decode(MyDict, &r, &arena);
    try expect(err == Error.UnsortedKeys);
}

// Can't ignore this because the unknown key is duplicated
test "decode_dict_ignore_4" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const MyDict = struct {
        foo: u8,
    };
    // nested = d3:eeed1:ei7eee
    // bar, foo, nested, nested
    const encoded = "d3:bari321e3:fooi3e6:nestedd3:eeed1:ei7eee6:nestedd3:eeed1:ei7eeee";
    var r = Reader.fixed(encoded);
    const err = decode(MyDict, &r, &arena);
    try expect(err == Error.DuplicateKey);
}

test "decode_str_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "3:hih";
    var r = Reader.fixed(encoded);
    const view = try decode([]u8, &r, &arena);
    try expect(mem.eql(u8, view.*, "hih"));
    try expect(r.seek == encoded.len - 1);
}

test "decode_str_2" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "10:hihhihhihh";
    var r = Reader.fixed(encoded);
    const view = try decode([]u8, &r, &arena);
    try expect(mem.eql(u8, view.*, "hihhihhihh"));
    try expect(r.seek == encoded.len - 1);
}

test "decode_str_3" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "3:hih";
    var r = Reader.fixed(encoded);
    const view = (try decode([]u8, &r, &arena)).*;
    try expect(mem.eql(u8, view, "hih"));
    try expect(r.seek == encoded.len - 1);
}

test "decode_str_4" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    // TODO: error?
    const encoded = "03:hih";
    var r = Reader.fixed(encoded);
    const view = try decode([]u8, &r, &arena);
    try expect(mem.eql(u8, view.*, "hih"));
    try expect(r.seek == encoded.len - 1);
}

test "decode_str_5" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "7:hih";
    var r = Reader.fixed(encoded);
    const err = decode([]u8, &r, &arena);
    try expect(err == Error.MalformedBuffer);
}

test "decode_str_6" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "3:hih";
    var r = Reader.fixed(encoded);
    const err = decode([2]u8, &r, &arena);
    try expect(err == Error.StringWrongLen);
}

test "decode_str_7" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "1:hih";
    var r = Reader.fixed(encoded);
    const err = decode([2]u8, &r, &arena);
    try expect(err == Error.StringWrongLen);
}

test "decode_str_8" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "7:hih";
    var r = Reader.fixed(encoded);
    const err = decode([2]u8, &r, &arena);
    try expect(err == Error.StringWrongLen);
}

test "decode_empty_str_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "0:";
    var r = Reader.fixed(encoded);
    const view = try decode([]u8, &r, &arena);
    try expect(view.*.len == 0);
    try expect(mem.eql(u8, view.*, ""));
}

test "decode_empty_str_2" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "0:";
    var r = Reader.fixed(encoded);
    const view = try decode([0]u8, &r, &arena);
    try expect(view.*.len == 0);
    try expect(mem.eql(u8, view, ""));
}

test "decode_arr_str_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "3:hih";
    var r = Reader.fixed(encoded);
    const arr = try decode([3]u8, &r, &arena);
    try expect(mem.eql(u8, arr, "hih"));
    try expect(r.seek == encoded.len - 1);
}

test "decode_u8_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i50e";
    var r = Reader.fixed(encoded);
    const num = try decode(u8, &r, &arena);
    try expect(num.* == 50);
    try expect(r.seek == encoded.len - 1);
}

test "decode_u8_2" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i0e";
    var r = Reader.fixed(encoded);
    const num = try decode(u8, &r, &arena);
    try expect(num.* == 0);
    try expect(r.seek == encoded.len - 1);
}

test "decode_u8_3" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i255e";
    var r = Reader.fixed(encoded);
    const num = try decode(u8, &r, &arena);
    try expect(num.* == 255);
    try expect(r.seek == encoded.len - 1);
}

test "decode_i8" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i-50e";
    var r = Reader.fixed(encoded);
    const num = try decode(i8, &r, &arena);
    try expect(num.* == -50);
    try expect(r.seek == encoded.len - 1);
}

test "decode_u16" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i65535e";
    var r = Reader.fixed(encoded);
    const num = try decode(u16, &r, &arena);
    try expect(num.* == 65_535);
    try expect(r.seek == encoded.len - 1);
}

test "decode_i16_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i-32768e";
    var r = Reader.fixed(encoded);
    const num = try decode(i16, &r, &arena);
    try expect(num.* == std.math.minInt(i16));
    try expect(r.seek == encoded.len - 1);
}

// Test the max value of a signed int and that the minus sign is optional.
test "decode_i16_2" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i32767e";
    var r = Reader.fixed(encoded);
    const num = try decode(i16, &r, &arena);
    try expect(num.* == 32_767);
    try expect(r.seek == encoded.len - 1);
}

test "decode_u32" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i4294967295e";
    var r = Reader.fixed(encoded);
    const num = try decode(u32, &r, &arena);
    try expect(num.* == 4_294_967_295);
    try expect(r.seek == encoded.len - 1);
}

test "decode_i32" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i-2147483648e";
    var r = Reader.fixed(encoded);
    const num = try decode(i32, &r, &arena);
    try expect(num.* == -2_147_483_648);
    try expect(r.seek == encoded.len - 1);
}

test "decode_zero" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i0e";
    var r = Reader.fixed(encoded);
    const num = try decode(u8, &r, &arena);
    try expect(num.* == 0);
    try expect(r.seek == encoded.len - 1);
}

test "decode_leading_zero_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i02e";
    var r = Reader.fixed(encoded);
    const err = decode(u8, &r, &arena);
    try expect(err == Error.LeadingZero);
}

test "decode_leading_zero_2" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i-0e";
    var r = Reader.fixed(encoded);
    const err = decode(i8, &r, &arena);
    try expect(err == Error.LeadingZero);
}

test "decode_overflow_1" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i256e";
    var r = Reader.fixed(encoded);
    const err = decode(u8, &r, &arena);
    try expect(err == error.Overflow);
}

test "decode_overflow_2" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i-296e";
    var r = Reader.fixed(encoded);
    const err = decode(i8, &r, &arena);
    try expect(err == error.Overflow);
}

test "decode_non_int" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i12#e";
    var r = Reader.fixed(encoded);
    const err = decode(i8, &r, &arena);
    try expect(err == error.InvalidCharacter);
}

test "decode_int_missing_e" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "i12";
    var r = Reader.fixed(encoded);
    const err = decode(i8, &r, &arena);
    try expect(err == Error.OutOfBounds);
}

test "decode_str_with_garbage" {
    // should ignore all the rest of the string
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "2:higarbage";
    var r = Reader.fixed(encoded);
    const hi = try decode([]u8, &r, &arena);
    try expect(mem.eql(u8, hi.*, "hi"));
    try expect(r.seek == 3);
}

test "decode_str_no_len" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = ":hih";
    var r = Reader.fixed(encoded);
    const err = decode([]u8, &r, &arena);
    try expect(err == error.MalformedBuffer);
}

test "decode_str_missing_colon" {
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();
    const encoded = "10hihhihhihh";
    var r = Reader.fixed(encoded);
    const err = decode([]u8, &r, &arena);
    try expect(err == Error.MissingColon);
}

const File = struct {
    length: u64,
    path: [][]u8,
};

const FilesOrLength = enum(u1) {
    files,
    length,
};

const Info = struct {
    // files: []File,
    files_or_length: union(FilesOrLength) {
        files: []File,
        length: u64,
    },
    name: []u8,
    @"piece length": u64,
    pieces: []u8,
};

test "decode_real_metainfo" {
    const Mock = struct {
        info: Info,
    };
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();

    const io = @constCast(&Io.Threaded.init(alloc, .{})).io();
    const file = try Io.Dir.cwd().openFile(io, "./mocks/mock.torrent", .{});
    var buf: [56110]u8 = undefined;
    const read = try file.readPositionalAll(io, &buf, 0);
    const slice = buf[0..read];

    var r = Reader.fixed(slice);
    const decoded = (try decode(Mock, &r, &arena)).*;

    const files = decoded.info.files_or_length.files;
    // const files = decoded.info.files;

    try expect(files[0].length == 394589844);
    try expect(mem.eql(u8, files[0].path[0], "Dive1"));
    try expect(mem.eql(u8, files[0].path[1], "Voice.pac"));
    try expect(decoded.info.@"piece length" == 4194304);
    try expect(decoded.info.pieces.len == 40220);
    try expect(decoded.info.pieces[0] == 0x8e);
    try expect(decoded.info.pieces[1] == 0x62);
    try expect(decoded.info.pieces[2] == 0x4b);
    try expect(mem.eql(u8, decoded.info.name, "Abcdr Tre"));
}

test "decode_union" {
    const Tag = enum(u1) { a, b };
    const U = union(Tag) { a: u8, b: []u8 };
    const alloc = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(alloc);
    defer arena.deinit();

    const encoded = "d1:b5:abcdee";
    var r = Reader.fixed(encoded);
    const decoded = (try decode(U, &r, &arena)).*;

    try expect(mem.eql(u8, decoded.b, "abcde"));
}
