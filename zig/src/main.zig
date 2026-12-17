const std = @import("std");
const rep = @import("./representation.zig");

extern "c" fn GC_malloc(size: usize) ?*anyopaque;
extern "c" fn GC_size(p: ?*const anyopaque) usize;
extern "c" fn scheme_entry() i64;

pub fn main() void {
    rep.show(scheme_entry());
    std.debug.print("\n", .{});
}

fn gcAlloc(comptime T: type, bytes: usize) [*]T {
    return @ptrCast(@alignCast(GC_malloc(bytes).?));
}

fn tagged(p: anytype, tag: i64) i64 {
    return @as(i64, @intCast(@intFromPtr(p))) | tag;
}

export fn _scheme_cons(car: i64, cdr: i64) callconv(.c) i64 {
    const p = gcAlloc(i64, 2 * rep.WORDSIZE);
    p[0] = car;
    p[1] = cdr;
    return tagged(p, rep.PAIR_TAG);
}

export fn _scheme_make_string(length: i64, filled_by: i64) callconv(.c) i64 {
    const len: usize = @intCast(length >> rep.FIXNUM_SHIFT);
    const p = gcAlloc(i64, rep.WORDSIZE + len);
    p[0] = @intCast(len);
    const body: [*]u8 = @ptrCast(p + 1);
    @memset(body[0..len], @truncate(@as(u64, @bitCast(filled_by >> rep.CHAR_SHIFT))));
    return tagged(p, rep.STR_TAG);
}

export fn _scheme_make_vector(length: i64, filled_by: i64) callconv(.c) i64 {
    const len: usize = @intCast(length >> rep.FIXNUM_SHIFT);
    const p = gcAlloc(i64, rep.WORDSIZE * (1 + len));
    p[0] = @intCast(len);
    @memset((p + 1)[0..len], filled_by);
    return tagged(p, rep.VEC_TAG);
}

export fn _scheme_make_closure(fn_pointer: i64, env: i64) callconv(.c) i64 {
    const p = gcAlloc(i64, 2 * rep.WORDSIZE);
    p[0] = fn_pointer;
    p[1] = env;
    return tagged(p, rep.CLOSURE_TAG);
}

fn untag(x: i64, tag: i64) [*]i64 {
    return @ptrFromInt(@as(usize, @intCast(x - tag)));
}

test "make-vector writes exactly len elements" {
    const len = 1;
    const p = untag(_scheme_make_vector(len << rep.FIXNUM_SHIFT, 42 << rep.FIXNUM_SHIFT), rep.VEC_TAG);
    try std.testing.expect(GC_size(p) >= (len + 2) * rep.WORDSIZE);
    try std.testing.expectEqual(@as(i64, 42 << rep.FIXNUM_SHIFT), p[len]);
    try std.testing.expectEqual(@as(i64, 0), p[len + 1]);
}

test "make-string writes exactly len bytes" {
    const len = 1;
    const p = untag(_scheme_make_string(len << rep.FIXNUM_SHIFT, ('q' << rep.CHAR_SHIFT) | rep.CHAR_TAG), rep.STR_TAG);
    try std.testing.expect(GC_size(p) >= rep.WORDSIZE + len + 1);
    const body: [*]u8 = @ptrCast(p + 1);
    try std.testing.expectEqual(@as(u8, 'q'), body[len - 1]);
    try std.testing.expectEqual(@as(u8, 0), body[len]);
}
