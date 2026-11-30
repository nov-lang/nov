/* Readonly, nonescaping array windows. Include shared_array.h after declaring
 * nov_rt_heap. Only object is a GC root; never retain an interior data pointer.
 * The frontend excludes owner mutation while a view is live. */
#ifndef NOV_ARRAY_VIEW_H
#define NOV_ARRAY_VIEW_H
#include <stdbool.h>
#ifndef NOV_ARRAY_VIEW_DEFINED
#define NOV_ARRAY_VIEW_DEFINED
typedef struct { void *object; uintptr_t start, len; } nov_array_view;
#endif

static inline nov_array_view nov_array_view_of(nov_shared_array a) {
    return (nov_array_view){a.object, 0, nov_shared_array_len(a)};
}
static inline uintptr_t nov_array_view_len(nov_array_view a) { return a.len; }
static inline uintptr_t nov_array_view_bound(intptr_t bound, uintptr_t len) {
    if (bound < 0) {
        const uintptr_t magnitude = (uintptr_t)0 - (uintptr_t)bound;
        if (magnitude > len) NOV_GC_PANIC("array slice out of bounds");
        return len - magnitude;
    }
    if ((uintptr_t)bound > len) NOV_GC_PANIC("array slice out of bounds");
    return (uintptr_t)bound;
}
static inline void nov_array_view_validate(nov_array_view a) {
    const uintptr_t len = nov_shared_array_len((nov_shared_array){a.object});
    if (a.start > len || a.len > len - a.start)
        NOV_GC_PANIC("array slice out of bounds");
}
static inline nov_array_view nov_array_view_slice(nov_array_view a, intptr_t start,
                                                 intptr_t end, bool has_end, bool inclusive) {
    uintptr_t first, last;
    nov_array_view_validate(a);
    first = nov_array_view_bound(start, a.len);
    last = has_end ? nov_array_view_bound(end, a.len) : a.len;
    if (has_end && inclusive) {
        if (last >= a.len) NOV_GC_PANIC("array slice out of bounds");
        ++last;
    }
    if (first > last) NOV_GC_PANIC("array slice out of bounds");
    /* Validation proves start + first <= owner length, without wrapping. */
    return (nov_array_view){a.object, a.start + first, last - first};
}
static inline uintptr_t nov_array_view_index(nov_array_view a, intptr_t index) {
    uintptr_t normalized;
    nov_array_view_validate(a);
    if (index < 0) {
        const uintptr_t magnitude = (uintptr_t)0 - (uintptr_t)index;
        if (magnitude > a.len) NOV_GC_PANIC("array index out of bounds");
        normalized = a.len - magnitude;
    } else {
        normalized = (uintptr_t)index;
        if (normalized >= a.len) NOV_GC_PANIC("array index out of bounds");
    }
    return a.start + normalized;
}
/* Index is absolute in the original owner. Data is reacquired for every read. */
static inline const void *nov_array_view_at(nov_array_view a, intptr_t index, size_t size) {
    const uintptr_t absolute = nov_array_view_index(a, index);
    if (!size || absolute >= SIZE_MAX / size) NOV_GC_PANIC("array size overflow");
    return (const unsigned char *)nov_shared_array_data((nov_shared_array){a.object}) + (size_t)absolute * size;
}
static inline nov_shared_array nov_array_view_materialize(nov_array_view a,
                                                          const nov_gc_descriptor *element) {
    nov_shared_array result;
    size_t offset, bytes;
    void **slots[] = {&a.object};
    nov_gc_roots frame = {0};
    nov_array_view_validate(a);
    (void)nov_shared_array_bytes(a.start + a.len, element);
    offset = nov_shared_array_bytes(a.start, element);
    bytes = nov_shared_array_bytes(a.len, element);
    nov_gc_push(&nov_rt_heap, &frame, slots, 1);
    result = nov_shared_array_new(a.len, a.len, element);
    if (bytes) memcpy(nov_shared_array_data(result),
                      (const unsigned char *)nov_shared_array_data((nov_shared_array){a.object}) + offset, bytes);
    nov_gc_pop(&nov_rt_heap, &frame);
    return result;
}
#endif
