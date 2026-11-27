/* Ordinary transfers share stable managed array handles. Aggregates copy inline
 * with shallow children; recursive detachment is an explicit emitter operation. */
static inline void *nov_array_data(nov_array a) { return nov_shared_array_data(a); }
static inline uintptr_t nov_array_len(nov_array a) { return nov_shared_array_len(a); }
static inline uintptr_t nov_array_cap(nov_array a) { return nov_shared_array_cap(a); }
static inline nov_array nov_array_new(uintptr_t len, uintptr_t cap, const nov_gc_descriptor *element) {
    return nov_shared_array_new(len, cap, element);
}
static inline nov_array nov_array_clone(nov_array a, const nov_gc_descriptor *element) {
    void **slots[] = { &a.object };
    nov_gc_roots frame = {0};
    nov_gc_push(&nov_rt_heap, &frame, slots, 1);
    const uintptr_t len = nov_array_len(a);
    nov_array b = nov_array_new(len, len, element);
    if (len) memcpy(nov_array_data(b), nov_array_data(a), (size_t)len * element->size);
    nov_gc_pop(&nov_rt_heap, &frame);
    return b;
}
static inline uintptr_t nov_array_slice_bound(intptr_t bound, uintptr_t len) {
    if (bound < 0) {
        const uintptr_t magnitude = (uintptr_t)0 - (uintptr_t)bound;
        if (magnitude > len) nov_rt_panic("array slice out of bounds");
        return len - magnitude;
    }
    if ((uintptr_t)bound > len) nov_rt_panic("array slice out of bounds");
    return (uintptr_t)bound;
}
static inline nov_array nov_array_slice(nov_array a, intptr_t start, intptr_t end, bool has_end, bool inclusive, const nov_gc_descriptor *element) {
    const uintptr_t len = nov_array_len(a);
    const uintptr_t first = nov_array_slice_bound(start, len);
    uintptr_t last = has_end ? nov_array_slice_bound(end, len) : len;
    if (has_end && inclusive) {
        if (last >= len) nov_rt_panic("array slice out of bounds");
        ++last;
    }
    if (first > last) nov_rt_panic("array slice out of bounds");
    void **slots[] = { &a.object };
    nov_gc_roots frame = {0};
    nov_gc_push(&nov_rt_heap, &frame, slots, 1);
    nov_array result = nov_array_new(last - first, last - first, element);
    /* Publish shallow child handles before recursive emitter copies allocate. */
    if (last != first) memcpy(nov_array_data(result), (const unsigned char *)nov_array_data(a) + (size_t)first * element->size, (size_t)(last - first) * element->size);
    nov_gc_pop(&nov_rt_heap, &frame);
    return result;
}
static inline void nov_array_clear(nov_array *a, const nov_gc_descriptor *element) {
    nov_shared_array_clear(*a, element);
}
static inline uintptr_t nov_array_index(nov_array a, intptr_t index) {
    return nov_shared_array_index(a, index);
}
/* Pure concatenation always allocates a new outer object and shares children. */
static inline nov_array nov_array_append(nov_array a, nov_array b, const nov_gc_descriptor *element) {
    const uintptr_t left = nov_array_len(a), right = nov_array_len(b);
    const uintptr_t len = nov_shared_array_sum(left, right);
    uintptr_t cap = nov_array_cap(a);
    if (cap < len) cap = cap <= UINTPTR_MAX / 2 && cap * 2 >= len ? cap * 2 : len;
    void **slots[] = { &a.object, &b.object };
    nov_gc_roots frame = {0};
    nov_gc_push(&nov_rt_heap, &frame, slots, 2);
    nov_array result = nov_array_new(len, cap, element);
    if (left) memcpy(nov_array_data(result), nov_array_data(a), (size_t)left * element->size);
    if (right) memcpy((unsigned char *)nov_array_data(result) + (size_t)left * element->size, nov_array_data(b), (size_t)right * element->size);
    nov_gc_pop(&nov_rt_heap, &frame);
    return result;
}
