/* One memo per explicit clone; ordinary transfers share array handles. */
typedef struct nov_clone_entry nov_clone_entry;
struct nov_clone_entry {
    nov_clone_entry *next;
    nov_array source, target;
    nov_gc_roots roots;
    void **slots[2];
};
typedef struct { nov_clone_entry *entries; } nov_clone_context;

static inline nov_array nov_clone_array(nov_clone_context *context, nov_array source,
                                        const nov_gc_descriptor *element, bool *fresh) {
    /* Capability views can have distinct element descriptors for one object.
     * Empty objects have identities too; backing pointers are never keys. */
    for (nov_clone_entry *entry = context->entries; entry; entry = entry->next) {
        if (entry->source.object == source.object) {
            *fresh = false;
            return entry->target;
        }
    }
    *fresh = true;
    nov_clone_entry *entry = NOV_GC_MALLOC(sizeof *entry);
    if (!entry) {
        nov_gc_collect(&nov_rt_heap);
        entry = NOV_GC_MALLOC(sizeof *entry);
        if (!entry) nov_rt_panic("GC allocation failed");
    }
    *entry = (nov_clone_entry){0};
    entry->source = source;
    entry->slots[0] = &entry->source.object;
    entry->slots[1] = &entry->target.object;
    /* Scratch entries have stable addresses. Separate roots allow recursive
     * copy frames to pop normally while memoized results remain reachable. */
    nov_gc_register_globals(&nov_rt_heap, &entry->roots, entry->slots, 2);
    entry->next = context->entries;
    context->entries = entry;
    entry->target = nov_array_clone(source, element);
    return entry->target;
}
static inline void nov_clone_dispose(nov_clone_context *context) {
    while (context->entries) {
        nov_clone_entry *entry = context->entries;
        context->entries = entry->next;
        nov_gc_unregister_globals(&nov_rt_heap, &entry->roots);
        NOV_GC_FREE(entry);
    }
}
