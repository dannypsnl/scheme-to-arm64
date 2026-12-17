const print = @import("std").debug.print;

pub const WORDSIZE = 8;
pub const FIXNUM_MASK = 3;
pub const FIXNUM_TAG = 0;
pub const FIXNUM_SHIFT = 2;
pub const CHAR_MASK = 0xff;
pub const CHAR_TAG = 7;
pub const CHAR_SHIFT = 8;
pub const BOOL_MASK = 0xff;
pub const BOOL_TAG = 15;
pub const BOOL_SHIFT = 8;
pub const PTR_MASK = 7;
pub const PAIR_TAG = 1;
pub const VEC_TAG = 2;
pub const STR_TAG = 3;
pub const VOID_TAG = 5;
pub const CLOSURE_TAG = 6;

fn putchar(x: u8) void {
    print("{c}", .{x});
}

fn untag(comptime T: type, x: i64, tag: i64) ?[*]T {
    return @ptrFromInt(@as(usize, @intCast(x - tag)));
}

fn showPair(x: i64) void {
    var ptr = untag(i64, x, PAIR_TAG) orelse {
        print("()", .{});
        return;
    };
    putchar('(');
    show(ptr[0]);
    var cdr = ptr[1];
    while ((cdr & PTR_MASK) == PAIR_TAG) {
        ptr = untag(i64, cdr, PAIR_TAG) orelse break;
        putchar(' ');
        show(ptr[0]);
        cdr = ptr[1];
    }
    if ((cdr & PTR_MASK) != PAIR_TAG) {
        print(" . ", .{});
        show(cdr);
    }
    putchar(')');
}

pub fn show(x: i64) void {
    if ((x & FIXNUM_MASK) == FIXNUM_TAG) {
        print("{d}", .{x >> FIXNUM_SHIFT});
    } else if ((x & CHAR_MASK) == CHAR_TAG) {
        const char: u8 = @truncate(@as(u64, @bitCast(x >> CHAR_SHIFT)));
        switch (char) {
            0 => print("#\\nul", .{}),
            ' ' => print("#\\space", .{}),
            '\n' => print("#\\newline", .{}),
            else => print("#\\{c}", .{char}),
        }
    } else if ((x & BOOL_MASK) == BOOL_TAG) {
        print("{s}", .{if ((x >> BOOL_SHIFT) != 0) "#t" else "#f"});
    } else if ((x & PTR_MASK) == VOID_TAG) {} else if ((x & PTR_MASK) == PAIR_TAG) {
        showPair(x);
    } else if ((x & PTR_MASK) == STR_TAG) {
        const ptr = untag(i64, x, STR_TAG).?;
        const len: usize = @intCast(ptr[0]);
        const body: [*]u8 = @ptrCast(ptr + 1);
        print("\"{s}\"", .{body[0..len]});
    } else if ((x & PTR_MASK) == VEC_TAG) {
        const ptr = untag(i64, x, VEC_TAG).?;
        const len: usize = @intCast(ptr[0]);
        print("#(", .{});
        for ((ptr + 1)[0..len], 0..) |elem, i| {
            if (i != 0) putchar(' ');
            show(elem);
        }
        print(")", .{});
    } else if ((x & PTR_MASK) == CLOSURE_TAG) {
        print("<procedure>", .{});
    } else {
        print("bad: {d}", .{x});
    }
}
