//! Opt-in C11 runtime text for managed scalar-array backing.
//! Scalar-only C emission stays unchanged.
const std = @import("std");
const builtin = @import("builtin");
const CEmitter = @import("CEmitter.zig");
const Ir = @import("Ir.zig");

pub const source = @embedFile("runtime/gc.h");
pub const shared_array_source = @embedFile("runtime/shared_array.h");
pub const array_view_source = @embedFile("runtime/array_view.h");

test "GC template is embedded without changing scalar emission" {
    var ir = Ir.init(std.testing.allocator);
    defer ir.deinit();
    const c = try CEmitter.emit(std.testing.allocator, &ir, null);
    defer std.testing.allocator.free(c);
    try std.testing.expect(std.mem.indexOf(u8, source, "nov_gc_collect") != null);
    try std.testing.expect(std.mem.indexOf(u8, c, "nov_gc_") == null);
}

// Entirely standalone C: no Nov source, emitter, or production array helpers.
const shared_array_harness =
    \\#include <assert.h>
    \\#include <stdlib.h>
    \\#include <string.h>
    \\static size_t attempts, outstanding, fail_from, fail_once;
    \\static void *test_malloc(size_t size) {
    \\    void *p;
    \\    ++attempts;
    \\    if ((fail_from && attempts >= fail_from) || attempts == fail_once) return NULL;
    \\    p = malloc(size);
    \\    if (p) ++outstanding;
    \\    return p;
    \\}
    \\static void test_free(void *p) {
    \\    assert(p && outstanding);
    \\    --outstanding;
    \\    free(p);
    \\}
    \\#define NOV_GC_MALLOC test_malloc
    \\#define NOV_GC_FREE test_free
    \\#include "gc.h"
    \\static nov_gc_heap nov_rt_heap;
    \\#include "shared_array.h"
    \\#include "shared_array.h"
    \\#include "array_view.h"
    \\#include "array_view.h"
    \\_Static_assert(sizeof(nov_shared_array) == sizeof(void *), "one word handle");
    \\static const nov_gc_descriptor integer = {sizeof(uintptr_t), _Alignof(uintptr_t), 0, NULL};
    \\typedef struct { uintptr_t tag; nov_shared_array child; void *other; } nested;
    \\static const size_t nested_offsets[] = {offsetof(nested, child.object), offsetof(nested, other)};
    \\static const nov_gc_descriptor managed = {sizeof(nested), _Alignof(nested), 2, nested_offsets};
    \\static uintptr_t *data(nov_shared_array a) { return nov_shared_array_data(a); }
    \\static nested *children(nov_shared_array a) { return nov_shared_array_data(a); }
    \\static void empty_heap(void) {
    \\    nov_gc_collect(&nov_rt_heap);
    \\    assert(!nov_rt_heap.live_objects && !nov_rt_heap.live_bytes && !outstanding);
    \\    assert(!nov_rt_heap.frames && !nov_rt_heap.globals);
    \\}
    \\static void aliases(void) {
    \\    nov_shared_array a = {0}, alias = {0}, b = {0}, c = {0}, empty = {0};
    \\    void **slots[] = {&a.object, &alias.object, &b.object, &c.object, &empty.object};
    \\    nov_gc_roots frame = {0};
    \\    void *identity, *old_data;
    \\    uintptr_t i;
    \\    assert(!nov_shared_array_data(a) && !nov_shared_array_len(a) && !nov_shared_array_cap(a));
    \\    nov_gc_push(&nov_rt_heap, &frame, slots, 5);
    \\    a = nov_shared_array_new(0, 0, &integer);
    \\    empty = nov_shared_array_new(0, 0, &integer);
    \\    assert(a.object && empty.object && a.object != empty.object);
    \\    alias = a;
    \\    identity = a.object;
    \\    b = nov_shared_array_new(2, 8, &integer);
    \\    data(b)[0] = 17; data(b)[1] = 29;
    \\    nov_shared_array_extend(a, b, &integer);
    \\    assert(alias.object == identity && a.object == identity);
    \\    assert(nov_shared_array_len(alias) == 2 && nov_shared_array_cap(alias) == 2);
    \\    assert(data(alias) == data(a) && data(alias)[1] == 29);
    \\    assert(nov_shared_array_index(a, 0) == 0 && nov_shared_array_index(a, 1) == 1);
    \\    assert(nov_shared_array_index(a, -1) == 1 && nov_shared_array_index(a, -2) == 0);
    \\    old_data = data(a);
    \\    nov_shared_array_extend(a, a, &integer);
    \\    assert(a.object == identity && data(alias) != old_data);
    \\    assert(nov_shared_array_len(alias) == 4 && data(alias)[2] == 17 && data(alias)[3] == 29);
    \\    c = nov_shared_array_concat(a, b, &integer);
    \\    assert(c.object != a.object && c.object != b.object && data(c) != data(a));
    \\    assert(nov_shared_array_len(c) == 6 && data(c)[4] == 17);
    \\    data(c)[0] = 99;
    \\    assert(data(a)[0] == 17);
    \\    old_data = data(alias);
    \\    nov_shared_array_clear(a, &integer);
    \\    assert(!nov_shared_array_len(alias) && nov_shared_array_cap(alias) == 4);
    \\    assert(data(alias) == old_data);
    \\    for (i = 0; i < 4; ++i) assert(!data(alias)[i]);
    \\    // Rebinding a handle cannot rebind another handle to the same object.
    \\    a = nov_shared_array_new(1, 1, &integer);
    \\    assert(a.object != identity && alias.object == identity && !nov_shared_array_len(alias));
    \\    nov_shared_array_extend(alias, b, &integer);
    \\    assert(nov_shared_array_len(alias) == 2 && nov_shared_array_len(a) == 1);
    \\    assert(nov_shared_array_cap(alias) == 4 && data(alias)[0] == 17);
    \\    // Each extension allocates new backing, but never replaces the header.
    \\    for (i = 0; i < 64; ++i) {
    \\        nov_shared_array_extend(alias, b, &integer);
    \\        nov_gc_collect(&nov_rt_heap);
    \\        assert(alias.object == identity && nov_shared_array_len(alias) == 4 + i * 2);
    \\        assert(data(alias)[nov_shared_array_len(alias) - 1] == 29);
    \\        assert(nov_rt_heap.live_objects == 9 && outstanding == 9);
    \\    }
    \\    nov_shared_array_clear(empty, &integer);
    \\    a = nov_shared_array_concat(empty, empty, &integer);
    \\    assert(a.object && a.object != empty.object && !data(a));
    \\    nov_shared_array_extend(empty, empty, &integer);
    \\    assert(empty.object && !nov_shared_array_len(empty));
    \\    nov_gc_pop(&nov_rt_heap, &frame);
    \\    empty_heap();
    \\}
    \\static void nested_values(void) {
    \\    nov_shared_array child = {0}, a = {0}, b = {0}, c = {0};
    \\    void **slots[] = {&child.object, &a.object, &b.object, &c.object};
    \\    nov_gc_roots frame = {0};
    \\    void *identity;
    \\    size_t before;
    \\    nov_gc_push(&nov_rt_heap, &frame, slots, 4);
    \\    child = nov_shared_array_new(1, 1, &integer);
    \\    data(child)[0] = 123;
    \\    a = nov_shared_array_new(1, 3, &managed);
    \\    children(a)[0].child = child;
    \\    children(a)[0].tag = 41;
    \\    children(a)[0].other = nov_gc_alloc(&nov_rt_heap, &integer);
    \\    *(uintptr_t *)children(a)[0].other = 456;
    \\    identity = child.object;
    \\    child.object = NULL;
    \\    b = nov_shared_array_concat(a, a, &managed);
    \\    assert(children(b)[0].child.object == identity && children(b)[1].child.object == identity);
    \\    assert(children(b)[0].other == children(a)[0].other);
    \\    children(b)[0].tag = 77;
    \\    assert(children(a)[0].tag == 41 && children(b)[1].tag == 41);
    \\    before = attempts;
    \\    nov_shared_array_extend(b, b, &managed);
    \\    assert(attempts == before + 1); // No recursive allocation/copy.
    \\    assert(children(b)[3].child.object == identity && children(b)[3].other == children(a)[0].other);
    \\    nov_shared_array_clear(a, &managed);
    \\    assert(!children(a)[0].child.object && !children(a)[0].other && !children(a)[0].tag);
    \\    a.object = NULL;
    \\    nov_gc_collect(&nov_rt_heap);
    \\    assert(nov_rt_heap.live_objects == 5);
    \\    assert(data(children(b)[3].child)[0] == 123 && *(uintptr_t *)children(b)[3].other == 456);
    \\    // Mutating a nested shared object remains visible through every shallow copy.
    \\    data(children(b)[0].child)[0] = 789;
    \\    assert(data(children(b)[2].child)[0] == 789);
    \\    c = nov_shared_array_new(1, 1, &managed);
    \\    children(c)[0].child = c; // A header/backing cycle, with a second edge to b.
    \\    children(c)[0].other = b.object;
    \\    b.object = NULL;
    \\    nov_gc_collect(&nov_rt_heap);
    \\    assert(nov_rt_heap.live_objects == 7);
    \\    nov_shared_array_clear(c, &managed);
    \\    nov_gc_collect(&nov_rt_heap);
    \\    assert(nov_rt_heap.live_objects == 2 && !nov_shared_array_len(c));
    \\    // An unreachable cycle must also be reclaimed without clear.
    \\    c = nov_shared_array_new(1, 1, &managed);
    \\    children(c)[0].child = c;
    \\    nov_gc_pop(&nov_rt_heap, &frame);
    \\    empty_heap();
    \\}
    \\static void internal_roots(void) {
    \\    nov_shared_array a = {0}, b = {0}, c = {0};
    \\    void **slots[] = {&a.object, &b.object, &c.object};
    \\    nov_gc_roots frame = {0};
    \\    void *identity;
    \\    nov_gc_push(&nov_rt_heap, &frame, slots, 3);
    \\    a = nov_shared_array_new(1, 1, &integer);
    \\    data(a)[0] = 31;
    \\    b = nov_shared_array_new(1, 1, &integer);
    \\    data(b)[0] = 47;
    \\    nov_gc_pop(&nov_rt_heap, &frame);
    \\    // No allocation between removing caller roots and entering the helper.
    \\    // Both inputs must survive both allocations made by concat itself.
    \\    fail_once = attempts + 2;
    \\    c = nov_shared_array_concat(a, b, &integer);
    \\    assert(nov_shared_array_len(c) == 2 && data(c)[0] == 31 && data(c)[1] == 47);
    \\    // a and b are still live: concat rooted them for all its collections.
    \\    // c is deliberately discarded before extend's next collection.
    \\    c.object = NULL;
    \\    identity = a.object;
    \\    fail_once = attempts + 1;
    \\    nov_shared_array_extend(a, b, &integer);
    \\    assert(a.object == identity && nov_shared_array_len(a) == 2);
    \\    assert(data(a)[0] == 31 && data(a)[1] == 47);
    \\    nov_gc_push(&nov_rt_heap, &frame, slots, 3);
    \\    nov_gc_collect(&nov_rt_heap);
    \\    assert(nov_rt_heap.live_objects == 4);
    \\    fail_once = 0;
    \\    nov_gc_pop(&nov_rt_heap, &frame);
    \\    empty_heap();
    \\}
    \\static void allocation_retries(void) {
    \\    nov_shared_array a = {0}, b = {0};
    \\    void **slots[] = {&a.object, &b.object};
    \\    nov_gc_roots frame = {0};
    \\    size_t phase;
    \\    nov_gc_push(&nov_rt_heap, &frame, slots, 2);
    \\    for (phase = 1; phase <= 2; ++phase) {
    \\        fail_once = attempts + phase;
    \\        a = nov_shared_array_new(1, 1, &integer);
    \\        data(a)[0] = 88;
    \\        fail_once = attempts + phase;
    \\        b = nov_shared_array_concat(a, a, &integer);
    \\        assert(data(b)[0] == 88 && data(b)[1] == 88);
    \\        fail_once = attempts + 1;
    \\        nov_shared_array_extend(b, b, &integer);
    \\        assert(data(b)[3] == 88);
    \\    }
    \\    fail_once = 0;
    \\    nov_gc_pop(&nov_rt_heap, &frame);
    \\    empty_heap();
    \\}
    \\static void views(void) {
    \\    nov_shared_array a = {0}, copy = {0}, child = {0};
    \\    nov_array_view view = {0}, sub = {0};
    \\    void **slots[] = {&a.object, &copy.object, &child.object, &view.object, &sub.object};
    \\    nov_gc_roots frame = {0};
    \\    size_t before;
    \\    nov_gc_push(&nov_rt_heap, &frame, slots, 5);
    \\    a = nov_shared_array_new(4, 4, &integer);
    \\    data(a)[0] = 10; data(a)[1] = 20; data(a)[2] = 30; data(a)[3] = 40;
    \\    before = attempts; fail_from = attempts + 1;
    \\    view = nov_array_view_slice(nov_array_view_of(a), -3, -1, true, true);
    \\    sub = nov_array_view_slice(view, 1, 0, false, true);
    \\    assert(view.object == a.object && view.start == 1 && nov_array_view_len(view) == 3);
    \\    assert(sub.object == a.object && sub.start == 2 && sub.len == 2);
    \\    assert(*(const uintptr_t *)nov_array_view_at(view, -3, sizeof(uintptr_t)) == 20);
    \\    assert(*(const uintptr_t *)nov_array_view_at(sub, -1, sizeof(uintptr_t)) == 40);
    \\    assert(!nov_array_view_slice(sub, 2, 0, false, false).len);
    \\    assert(!nov_array_view_slice((nov_array_view){0}, 0, 0, false, true).len);
    \\    assert(attempts == before); fail_from = 0;
    \\    a.object = NULL; view.object = NULL;
    \\    nov_gc_collect(&nov_rt_heap);
    \\    assert(*(const uintptr_t *)nov_array_view_at(sub, 0, sizeof(uintptr_t)) == 30);
    \\    copy = nov_array_view_materialize(sub, &integer);
    \\    assert(data(copy)[0] == 30 && copy.object != sub.object);
    \\    data(copy)[0] = 99;
    \\    assert(*(const uintptr_t *)nov_array_view_at(sub, 0, sizeof(uintptr_t)) == 30);
    \\    child = nov_shared_array_new(1, 1, &integer); data(child)[0] = 71;
    \\    a = nov_shared_array_new(2, 2, &managed);
    \\    children(a)[0].child = child; children(a)[1].child = child;
    \\    view = nov_array_view_of(a); child.object = NULL; a.object = NULL;
    \\    nov_gc_collect(&nov_rt_heap);
    \\    copy = nov_array_view_materialize(view, &managed);
    \\    assert(children(copy)[0].child.object == children(copy)[1].child.object);
    \\    assert(data(children(copy)[1].child)[0] == 71);
    \\    nov_gc_pop(&nov_rt_heap, &frame); empty_heap();
    \\}
    \\int main(int argc, char **argv) {
    \\    nov_shared_array a = {0}, b = {0};
    \\    void **slots[] = {&a.object, &b.object};
    \\    nov_gc_roots frame = {0};
    \\    nov_gc_init(&nov_rt_heap);
    \\    nov_rt_heap.collect_every_allocation = 1;
    \\    if (argc == 1) {
    \\        aliases(); nested_values(); internal_roots(); allocation_retries(); views();
    \\        nov_gc_shutdown(&nov_rt_heap);
    \\        assert(!outstanding);
    \\        return 0;
    \\    }
    \\    nov_gc_push(&nov_rt_heap, &frame, slots, 2);
    \\    if (!strncmp(argv[1], "view-", 5)) {
    \\        nov_array_view view;
    \\        a = nov_shared_array_new(2, 2, &integer);
    \\        view = nov_array_view_of(a);
    \\        if (!strcmp(argv[1], "view-min")) (void)nov_array_view_index(view, INTPTR_MIN);
    \\        else if (!strcmp(argv[1], "view-end")) (void)nov_array_view_index(view, 2);
    \\        else if (!strcmp(argv[1], "view-reverse")) (void)nov_array_view_slice(view, 2, 1, true, false);
    \\        else if (!strcmp(argv[1], "view-inclusive")) (void)nov_array_view_slice(view, 0, 2, true, true);
    \\        else if (!strcmp(argv[1], "view-bound-min")) (void)nov_array_view_slice(view, INTPTR_MIN, 0, false, false);
    \\        else if (!strcmp(argv[1], "view-overflow")) {
    \\            view.start = UINTPTR_MAX; view.len = 2;
    \\            (void)nov_array_view_slice(view, 1, 0, false, false);
    \\        } else if (!strcmp(argv[1], "view-byte-overflow")) {
    \\            nov_shared_array_header header = {NULL, UINTPTR_MAX, UINTPTR_MAX};
    \\            view = (nov_array_view){&header, SIZE_MAX / sizeof(uintptr_t), 1};
    \\            (void)nov_array_view_at(view, 0, sizeof(uintptr_t));
    \\        } else {
    \\            fail_from = attempts + (!strcmp(argv[1], "view-oom-header") ? 1 : 2);
    \\            b = nov_array_view_materialize(view, &integer);
    \\        }
    \\    } else if (!strcmp(argv[1], "oom-header")) {
    \\        fail_from = attempts + 1;
    \\        a = nov_shared_array_new(0, 0, &integer);
    \\    } else if (!strcmp(argv[1], "oom-backing")) {
    \\        fail_from = attempts + 2;
    \\        a = nov_shared_array_new(1, 1, &integer);
    \\    } else if (!strcmp(argv[1], "len-cap")) {
    \\        a = nov_shared_array_new(2, 1, &integer);
    \\    } else if (!strcmp(argv[1], "bytes")) {
    \\        a = nov_shared_array_new(0, UINTPTR_MAX, &integer);
    \\    } else if (!strcmp(argv[1], "metadata")) {
    \\        a = nov_shared_array_new(0, SIZE_MAX / sizeof(nested), &managed);
    \\    } else if (!strcmp(argv[1], "sum-extend") || !strcmp(argv[1], "sum-concat")) {
    \\        nov_shared_array_header left = {NULL, UINTPTR_MAX, UINTPTR_MAX}, right = {NULL, 1, 1};
    \\        a.object = &left; b.object = &right;
    \\        if (!strcmp(argv[1], "sum-extend")) nov_shared_array_extend(a, b, &integer);
    \\        else a = nov_shared_array_concat(a, b, &integer);
    \\    } else {
    \\        a = nov_shared_array_new(1, 1, &integer);
    \\        b = nov_shared_array_new(1, 1, &integer);
    \\        if (!strcmp(argv[1], "negative")) (void)nov_shared_array_index(a, -2);
    \\        else if (!strcmp(argv[1], "min-index")) (void)nov_shared_array_index(a, INTPTR_MIN);
    \\        else if (!strcmp(argv[1], "end-index")) (void)nov_shared_array_index(a, 1);
    \\        else if (!strcmp(argv[1], "max-index")) (void)nov_shared_array_index(a, INTPTR_MAX);
    \\        else if (!strcmp(argv[1], "empty-index")) {
    \\            nov_shared_array_clear(a, &integer);
    \\            (void)nov_shared_array_index(a, 0);
    \\        } else if (!strcmp(argv[1], "oom-extend")) {
    \\            fail_from = attempts + 1;
    \\            nov_shared_array_extend(a, b, &integer);
    \\        } else if (!strcmp(argv[1], "oom-concat-header")) {
    \\            fail_from = attempts + 1;
    \\            a = nov_shared_array_concat(a, b, &integer);
    \\        } else if (!strcmp(argv[1], "oom-concat-backing")) {
    \\            fail_from = attempts + 2;
    \\            a = nov_shared_array_concat(a, b, &integer);
    \\        }
    \\    }
    \\    assert(!"expected panic");
    \\    return 2;
    \\}
;

fn expectSharedArrayProcess(result: std.process.RunResult, code: u8, stderr: []const u8) !void {
    if (!std.meta.eql(std.process.Child.Term{ .exited = code }, result.term))
        std.debug.print("shared array process: {any}\n{s}\n{s}\n", .{ result.term, result.stdout, result.stderr });
    try std.testing.expectEqual(std.process.Child.Term{ .exited = code }, result.term);
    try std.testing.expectEqualStrings("", result.stdout);
    try std.testing.expectEqualStrings(stderr, result.stderr);
}

test "shared array and array view standalone forced GC aliases shallow copies cycles bounds overflow and OOM O0 O3" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    const zig_exe = std.testing.environ.getAlloc(allocator, "NOV_TEST_ZIG") catch null;
    defer if (zig_exe) |path| allocator.free(path);
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "gc.h", .data = source });
    try tmp.dir.writeFile(io, .{ .sub_path = "shared_array.h", .data = shared_array_source });
    try tmp.dir.writeFile(io, .{ .sub_path = "array_view.h", .data = array_view_source });
    try tmp.dir.writeFile(io, .{ .sub_path = "test.c", .data = shared_array_harness });
    const program = "shared-array-test" ++ (if (builtin.os.tag == .windows) ".exe" else "");
    const dir_path = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(dir_path);
    const program_path = try std.fs.path.join(allocator, &.{ dir_path, program });
    defer allocator.free(program_path);
    for ([_][]const u8{ "-O0", "-O3" }) |mode| {
        var argv: std.ArrayList([]const u8) = .empty;
        defer argv.deinit(allocator);
        try argv.appendSlice(allocator, if (zig_exe) |path| &.{ path, "cc" } else &.{"cc"});
        try argv.appendSlice(allocator, &.{ "-std=c11", mode, "-Wall", "-Wextra", "-Wpedantic", "-Werror", "-fstrict-aliasing", "-fsanitize=undefined", "-fno-sanitize-recover=all", "test.c", "-o", program });
        const compiled = try std.process.run(allocator, io, .{
            .argv = argv.items,
            .cwd = .{ .dir = tmp.dir },
            .timeout = .{ .duration = .{ .raw = .fromSeconds(60), .clock = .awake } },
        });
        defer allocator.free(compiled.stdout);
        defer allocator.free(compiled.stderr);
        try expectSharedArrayProcess(compiled, 0, "");
        const cases = [_]struct { arg: ?[]const u8 = null, message: []const u8 = "" }{
            .{},
            .{ .arg = "view-min", .message = "array index out of bounds" },
            .{ .arg = "view-end", .message = "array index out of bounds" },
            .{ .arg = "view-reverse", .message = "array slice out of bounds" },
            .{ .arg = "view-inclusive", .message = "array slice out of bounds" },
            .{ .arg = "view-bound-min", .message = "array slice out of bounds" },
            .{ .arg = "view-overflow", .message = "array slice out of bounds" },
            .{ .arg = "view-byte-overflow", .message = "array size overflow" },
            .{ .arg = "view-oom-header", .message = "GC allocation failed" },
            .{ .arg = "view-oom-backing", .message = "GC allocation failed" },
            .{ .arg = "negative", .message = "array index out of bounds" },
            .{ .arg = "min-index", .message = "array index out of bounds" },
            .{ .arg = "end-index", .message = "array index out of bounds" },
            .{ .arg = "max-index", .message = "array index out of bounds" },
            .{ .arg = "empty-index", .message = "array index out of bounds" },
            .{ .arg = "len-cap", .message = "array size overflow" },
            .{ .arg = "bytes", .message = "array size overflow" },
            .{ .arg = "sum-extend", .message = "array size overflow" },
            .{ .arg = "sum-concat", .message = "array size overflow" },
            .{ .arg = "metadata", .message = "GC allocation failed" },
            .{ .arg = "oom-header", .message = "GC allocation failed" },
            .{ .arg = "oom-backing", .message = "GC allocation failed" },
            .{ .arg = "oom-extend", .message = "GC allocation failed" },
            .{ .arg = "oom-concat-header", .message = "GC allocation failed" },
            .{ .arg = "oom-concat-backing", .message = "GC allocation failed" },
        };
        for (cases) |case| {
            const ran = try std.process.run(allocator, io, .{
                .argv = if (case.arg) |arg| &.{ program_path, arg } else &.{program_path},
                .cwd = .{ .dir = tmp.dir },
                .timeout = .{ .duration = .{ .raw = .fromSeconds(10), .clock = .awake } },
            });
            defer allocator.free(ran.stdout);
            defer allocator.free(ran.stderr);
            const expected = if (case.arg != null) try std.fmt.allocPrint(allocator, "panic: {s}\n", .{case.message}) else try allocator.dupe(u8, "");
            defer allocator.free(expected);
            try expectSharedArrayProcess(ran, if (case.arg != null) 1 else 0, expected);
        }
    }
}
