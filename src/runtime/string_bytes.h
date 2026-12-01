/* Exact-length copying conversions. The emitter roots operands and output slots.
 * Array construction roots its header while allocating backing; no safepoint
 * follows construction before the result is installed in its rooted output slot.
 * Without explicit demands, retain the standalone owned-array helper API. */
#if !defined(NOV_STRING_BYTES_DEMANDS) || defined(NOV_STRING_TO_BYTES)
static inline nov_array nov_string_to_bytes(nov_string text) {
    const nov_gc_descriptor byte = {sizeof(unsigned char), _Alignof(unsigned char), 0, NULL};
    nov_array result = nov_array_new(text.len, text.len, &byte);
    if (text.len) memcpy(nov_array_data(result), text.data, (size_t)text.len);
    return result;
}
#endif

#if !defined(NOV_STRING_BYTES_DEMANDS) || defined(NOV_BYTES_TO_STRING) || defined(NOV_BYTE_VIEW_TO_STRING)
static inline nov_string nov_bytes_copy_string(const unsigned char *data, uintptr_t len) {
    uintptr_t offset = 0;
    nov_string result = {0};
    if (len > SIZE_MAX) nov_rt_panic("string size overflow");
    /* Do not trust the caller: string values must always contain strict UTF-8. */
    while (offset < len) {
        const unsigned char lead = data[offset++];
        uint32_t value, minimum;
        uintptr_t extra;
        if (lead < 0x80u) continue;
        if (lead >= 0xc2u && lead <= 0xdfu) { value = lead & 0x1fu; minimum = 0x80u; extra = 1; }
        else if (lead >= 0xe0u && lead <= 0xefu) { value = lead & 0x0fu; minimum = 0x800u; extra = 2; }
        else if (lead >= 0xf0u && lead <= 0xf4u) { value = lead & 0x07u; minimum = 0x10000u; extra = 3; }
        else { nov_rt_panic("invalid UTF-8"); return result; }
        if (extra > len - offset) nov_rt_panic("invalid UTF-8");
        for (uintptr_t i = 0; i < extra; ++i) {
            const unsigned char next = data[offset++];
            if ((next & 0xc0u) != 0x80u) nov_rt_panic("invalid UTF-8");
            value = (value << 6) | (next & 0x3fu);
        }
        if (value < minimum || value > 0x10ffffu || (value >= 0xd800u && value <= 0xdfffu)) nov_rt_panic("invalid UTF-8");
    }
    if (!len) return result;
    const nov_gc_descriptor descriptor = {(size_t)len, _Alignof(unsigned char), 0, NULL};
    result.owner = nov_gc_alloc(&nov_rt_heap, &descriptor);
    result.data = (const unsigned char *)result.owner;
    result.len = len;
    memcpy(result.owner, data, (size_t)len);
    return result;
}
#endif

#if !defined(NOV_STRING_BYTES_DEMANDS) || defined(NOV_BYTES_TO_STRING)
static inline nov_string nov_bytes_to_string(nov_array bytes) {
    return nov_bytes_copy_string((const unsigned char *)nov_array_data(bytes), nov_array_len(bytes));
}
#endif

#ifdef NOV_BYTE_VIEW_TO_STRING
static inline nov_string nov_byte_view_to_string(nov_array_view bytes) {
    const unsigned char *data = NULL;
    nov_array_view_validate(bytes);
    /* Bounds validation proves start + len cannot wrap. Empty NULL owners must
     * not participate in pointer arithmetic, even with a zero offset. */
    if (bytes.start > SIZE_MAX || bytes.len > SIZE_MAX - bytes.start)
        nov_rt_panic("string size overflow");
    if (bytes.len)
        data = (const unsigned char *)nov_array_data((nov_array){bytes.object}) + (size_t)bytes.start;
    return nov_bytes_copy_string(data, bytes.len);
}
#endif
