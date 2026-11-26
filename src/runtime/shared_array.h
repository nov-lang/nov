/* Stable outer array objects. Include gc.h and declare nov_rt_heap before
 * this header. Callers root live handles via void *base slots across allocations;
 * data pointers are borrowed and must be reacquired after extend. Element
 * descriptors describe shallow values, including every managed pointer slot. */
#ifndef NOV_SHARED_ARRAY_H
#define NOV_SHARED_ARRAY_H
#ifndef NOV_GC_H
#include "gc.h"
#endif

#ifndef NOV_ARRAY_HANDLE_DEFINED
#define NOV_ARRAY_HANDLE_DEFINED
typedef struct { void *object; } nov_shared_array;
#endif
typedef struct {
    void *backing;
    uintptr_t len, cap;
} nov_shared_array_header;

static const size_t nov_shared_array_header_offsets[] = {
    offsetof(nov_shared_array_header, backing)
};
static const nov_gc_descriptor nov_shared_array_header_descriptor = {
    sizeof(nov_shared_array_header), _Alignof(nov_shared_array_header),
    1, nov_shared_array_header_offsets
};

static inline nov_shared_array_header *nov_shared_array_header_of(nov_shared_array a) {
    return (nov_shared_array_header *)a.object;
}
static inline void *nov_shared_array_data(nov_shared_array a) {
    return a.object ? nov_shared_array_header_of(a)->backing : NULL;
}
static inline uintptr_t nov_shared_array_len(nov_shared_array a) {
    return a.object ? nov_shared_array_header_of(a)->len : 0;
}
static inline uintptr_t nov_shared_array_cap(nov_shared_array a) {
    return a.object ? nov_shared_array_header_of(a)->cap : 0;
}

static inline size_t nov_shared_array_bytes(uintptr_t count, const nov_gc_descriptor *element) {
    nov_gc_validate(element);
    if (count > SIZE_MAX / element->size) NOV_GC_PANIC("array size overflow");
    return (size_t)count * element->size;
}
static inline uintptr_t nov_shared_array_sum(uintptr_t lhs, uintptr_t rhs) {
    if (rhs > UINTPTR_MAX - lhs) NOV_GC_PANIC("array size overflow");
    return lhs + rhs;
}

static inline nov_shared_array nov_shared_array_new(uintptr_t len, uintptr_t cap,
                                                    const nov_gc_descriptor *element) {
    void *object = NULL;
    void **slots[] = { &object };
    nov_gc_roots frame = {0};
    nov_shared_array_header *header;
    if (len > cap) NOV_GC_PANIC("array size overflow");
    (void)nov_shared_array_bytes(cap, element);
    nov_gc_push(&nov_rt_heap, &frame, slots, 1);
    object = nov_gc_alloc(&nov_rt_heap, &nov_shared_array_header_descriptor);
    header = (nov_shared_array_header *)object;
    if (cap) header->backing = nov_gc_alloc_repeated(&nov_rt_heap, element, (size_t)cap);
    header->len = len;
    header->cap = cap;
    nov_gc_pop(&nov_rt_heap, &frame);
    return (nov_shared_array){object};
}

static inline uintptr_t nov_shared_array_index(nov_shared_array a, intptr_t index) {
    const uintptr_t len = nov_shared_array_len(a);
    if (index < 0) {
        const uintptr_t magnitude = (uintptr_t)0 - (uintptr_t)index;
        if (magnitude > len) NOV_GC_PANIC("array index out of bounds");
        return len - magnitude;
    }
    if ((uintptr_t)index >= len) NOV_GC_PANIC("array index out of bounds");
    return (uintptr_t)index;
}

static inline void nov_shared_array_clear(nov_shared_array a, const nov_gc_descriptor *element) {
    nov_shared_array_header *header = nov_shared_array_header_of(a);
    size_t bytes = nov_shared_array_bytes(nov_shared_array_len(a), element);
    size_t i, j;
    if (!header) return;
    if (bytes) memset(header->backing, 0, bytes);
    /* Restore actual NULLs: the collector scans capacity, and C does not require
     * null pointers to have an all-zero object representation. */
    for (i = 0; i < (size_t)header->len && element->pointer_count; ++i) {
        for (j = 0; j < element->pointer_count; ++j) {
            void *null_pointer = NULL;
            memcpy((unsigned char *)header->backing + i * element->size +
                   element->pointer_offsets[j], &null_pointer, sizeof null_pointer);
        }
    }
    header->len = 0;
}

static inline void nov_shared_array_extend(nov_shared_array lhs, nov_shared_array rhs,
                                           const nov_gc_descriptor *element) {
    void *left = lhs.object, *right = rhs.object, *backing = NULL;
    void **slots[] = { &left, &right, &backing };
    nov_gc_roots frame = {0};
    uintptr_t left_len = nov_shared_array_len(lhs), right_len = nov_shared_array_len(rhs);
    uintptr_t len = nov_shared_array_sum(left_len, right_len);
    uintptr_t cap = nov_shared_array_cap(lhs);
    size_t left_bytes, right_bytes;
    nov_shared_array_header *header;
    if (!left) NOV_GC_PANIC("array invalid handle");
    if (cap < len) cap = cap <= UINTPTR_MAX / 2 && cap * 2 >= len ? cap * 2 : len;
    (void)nov_shared_array_bytes(cap, element);
    left_bytes = nov_shared_array_bytes(left_len, element);
    right_bytes = nov_shared_array_bytes(right_len, element);
    nov_gc_push(&nov_rt_heap, &frame, slots, 3);
    if (cap) backing = nov_gc_alloc_repeated(&nov_rt_heap, element, (size_t)cap);
    /* Fresh backing never overlaps either source, even for self-append. No
     * allocation or recursive element copying occurs between copy and publish. */
    if (left_bytes) memcpy(backing, nov_shared_array_data(lhs), left_bytes);
    if (right_bytes) memcpy((unsigned char *)backing + left_bytes,
                            nov_shared_array_data(rhs), right_bytes);
    header = (nov_shared_array_header *)left;
    header->backing = backing;
    header->len = len;
    header->cap = cap;
    nov_gc_pop(&nov_rt_heap, &frame);
}

static inline nov_shared_array nov_shared_array_concat(nov_shared_array lhs, nov_shared_array rhs,
                                                       const nov_gc_descriptor *element) {
    void *left = lhs.object, *right = rhs.object, *object = NULL;
    void **slots[] = { &left, &right, &object };
    nov_gc_roots frame = {0};
    uintptr_t len = nov_shared_array_sum(nov_shared_array_len(lhs), nov_shared_array_len(rhs));
    size_t left_bytes = nov_shared_array_bytes(nov_shared_array_len(lhs), element);
    size_t right_bytes = nov_shared_array_bytes(nov_shared_array_len(rhs), element);
    nov_shared_array result;
    (void)nov_shared_array_bytes(len, element);
    nov_gc_push(&nov_rt_heap, &frame, slots, 3);
    result = nov_shared_array_new(len, len, element);
    object = result.object;
    if (left_bytes) memcpy(nov_shared_array_data(result), nov_shared_array_data(lhs), left_bytes);
    if (right_bytes) memcpy((unsigned char *)nov_shared_array_data(result) + left_bytes,
                            nov_shared_array_data(rhs), right_bytes);
    nov_gc_pop(&nov_rt_heap, &frame);
    return result;
}
#endif
