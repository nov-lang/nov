# Internal GC foundation

`gc.h` is a standalone libc-only C11, nonmoving, single-threaded mark/sweep
collector for **fixed-layout internal objects**. `GcRuntime.zig.source` embeds
it conditionally for scalar/managed-array and immutable-string code generation alongside
`array.h` and on-demand `string.h` concatenation helpers. Closure programs also
use this collector for environments and captured cells.
Scalar-only emission without closures is unchanged. Managed emission defines `NOV_GC_PANIC` as
`nov_rt_panic` to share the emitted panic helper. The standalone
fallback follows the existing contract: flush stdout, `panic: <message>\n` on
stderr, exit 1. No external collector, finalizers, weak references, moving,
concurrency, or conservative stack scanning is involved.

## Layout and allocation

Initialize one `nov_gc_heap` with `nov_gc_init`; do not copy it or reinitialize a
live heap. Allocate using `nov_gc_alloc` (panic on failure) or
`nov_gc_try_alloc` (NULL on size overflow or exhausted allocation retry).
The descriptor and pointer-offset map are copied into the allocation itself, so
caller metadata need not outlive the allocation. `nov_gc_alloc_repeated` and its
try variant expand an element layout across a checked element count; arrays use
this to trace string owners and array backing fields inside string or nested-record
elements. Expanded offset storage scales with capacity times managed fields and is included in heap
accounting. Metadata and payload share one allocation and are freed together.
Use `sizeof(T)`, `_Alignof(T)` and sorted `offsetof(T, field)` entries. Every strong
managed field must be an actual C `void *` object and appear exactly once. Nested
inline records can be flattened into offsets. Do not describe arbitrary typed
pointer fields, union alternatives, function pointers, integers or foreign
pointers as managed fields. The descriptor is trusted compiler metadata: bounds,
alignment, and overlap are checked, but the runtime cannot verify its C types or
that no pointer fields were omitted.

Allocation includes an aligned private header; the returned pointer is the stable
payload base. Sizes, accounting additions and alignment are checked. Only positive
fixed payload sizes and fundamental alignment up to `_Alignof(max_align_t)` are
supported, not over-aligned objects. Repeated pointer-bearing layouts require
correctly aligned element strides; size/map/padding arithmetic is overflow-checked.
The payload
is zero-filled and every described pointer field is explicitly initialized to
NULL, so collection during partial initialization is safe. This promises byte
zeroes for scalar storage, not default constructors or language-level zero values.
Survivors never move. Unreachable objects, including cycles, are reclaimed.

`nov_array_clear` mutates the actual array slot (including a borrowed array or
nested struct field) without allocating. It zeroes all bytes of the old active
elements, then sets length to zero, retaining the backing pointer and capacity.
Zeroing is required because repeated GC descriptors trace the entire capacity,
not just the current length: removed string owners, nested-array backing and
closure environments must not remain strongly reachable through cleared elements.
Empty arrays, including NULL-backed arrays, require no memory access. The element
descriptor must match the backing layout; clearing does not construct defaults,
resize storage or change append's existing allocation behavior.

## Stable shared array representation

`shared_array.h` supplies the representation now used by emitted `nov_array`
values. `nov_shared_array` is one word containing a managed header-base pointer; its stable
header owns a traced backing pointer, length and capacity. Every fresh array,
including empty arrays, gets its own header. Aliases observe element changes,
append and clear; rebinding a handle does not change other handles.

Extend currently allocates fresh backing and publishes it into the existing
header after shallow copying both inputs; self-append is supported. Concat creates
a new header and shallow-copies values, preserving nested handles. Clear retains
capacity and zeros removed managed pointer slots. Roots protect input headers and
new backing across every allocation. Element pointers must be reacquired after
extend; this runtime does not replace static borrow checking.

Production assignments, arguments, returns, control-flow results and captures
share these handles. `array.h` routes updates to the shared object: element stores,
append and clear mutate it; `=` only rebinds the source handle. Structs/unions are
inline shallow values with shared array fields. Scalars/enums/ranges copy by value;
strings copy shared immutable descriptors. Array defaults materialize fresh objects
per constructor. Only explicit `@clone` detaches arrays; source slicing borrows
readonly views without copying elements.

Whole-program alias/borrow proof runs after all bodies and emits source-qualified
diagnostics. Readonly value traversals protect source objects; reference iteration
uses array permissions and roots the evaluated object, so callbacks may rebind the
original variable without redirecting borrowed elements. Cloned/unrelated writer
callbacks are permitted; true source writes reject. Implicit formatting, equality
and extrema hooks participate in traversal protection; nested unknown hooks remain
conservative. No runtime borrow checks or COW are introduced.

## Readonly array views

`array_view.h` supplies `nov_array_view { void *object; uintptr_t start, len; }`.
The owner is the original stable shared-array header, including for subslices;
`start` is an element offset, not a pointer into backing. Only the actual
`void *object` slot is registered as a GC root. Generated functions root view
parameters and temporaries across allocations, and formatting helpers retain
that root while nested converters run. Reads reacquire the owner's backing.
Branch/match and loop break/else merges shallow-copy the descriptor into rooted
function-scope storage without allocating. `ViewFlow` translates carrier liveness
on each incoming CFG edge, preserving possible owners without extending an arm's
loan into mutually exclusive siblings.

Views are readonly, nonescaping and nonstorable language values; the frontend
and whole-program proof exclude owner mutation while a view is live. Runtime
helpers do not implement dynamic borrow tracking. There is no view mutation,
reference-to-view, view equality, or new Nov builtin. Creation, subslicing,
indexing and length queries allocate nothing. Streaming formatting reuses array
formatting and allocates nothing unless an element's converter allocates;
`to_string` uses the existing allocating formatting sink.

Slice bounds match copied array slices: signed native indices, negative bounds
relative to the current window, omitted end at its length, and inclusive end
checked before incrementing. Empty end windows are valid. Helpers check owner
extent and offset arithmetic without signed overflow, including `INTPTR_MIN`.

Explicit `@clone(view)` materializes a shallow owned window and then invokes the
existing memoized graph clone. The outer array capability is chosen by the IR
result type; the element type must match exactly. This detaches recursive array
children while preserving repeated aliases within the cloned graph. The extra
outer allocation/copy is intentionally accepted for now; direct window-aware
memoized cloning is deferred. The internal copying `array_slice` operation and
its runtime helper remain for internal/source-free fixtures; source slicing
always produces a borrowed view.

`GcRuntime.zig` owns standalone C helper tests for owner retention, blocked
allocation during view operations, negative/inclusive bounds, overflow and
materialization OOM. `CEmitter.zig` owns source-free IR tests for all element
representations, view parameter roots, formatting, subslices, both clone outer
capabilities, recursive independence and alias topology. Both run generated C
at `-O0` and `-O3` with UBSan.

## Explicit clone memo

On-demand `clone.h` supplies one memo per explicit `@clone`, shared across the
whole recursive array/struct/active-union walk. Repeated array identities reuse
one cloned target; readonly/writable handles share memo entries when their child
layout matches. Entries are keyed by stable header identity, not backing pointers,
so empty arrays and aliases surviving backing replacement retain their identity.

Memo entries use `NOV_GC_MALLOC` / `NOV_GC_FREE` for stable scratch addresses.
Their source and target slots temporarily use the arbitrary-removal root registry,
not the LIFO frame stack, so recursive helper frames can pop normally. All memo
registrations and scratch entries are removed before the clone returns. Cloned
backing remains GC-managed. A failed memo allocation collects and retries once,
just like managed allocation; permanent exhaustion uses the standard panic contract.
Generated clone helpers root their source before this possible collection, and
previous memo entries retain partial targets across recursive retries.
Scalar/string/closure-only clones need no memo allocation. Ordinary transfers
share handles and do not use the memo. References cannot be cloned; `@clone(p.*)`
explicitly clones a borrowed value without copying its reference capability.

## Root discipline and C boundaries

All root slots must be real, initialized, address-stable `void *` variables.
Do **not** cast a `T **` to `void **`; use a canonical `void *` slot and cast its
value when accessing a payload. Root tables contain addresses of these slots:

```c
void *value = NULL;
void **slots[] = { &value };
nov_gc_roots frame = {0};
nov_gc_push(&heap, &frame, slots, 1);
value = nov_gc_alloc(&heap, &descriptor);
/* Initialize fields, call allocating functions, etc. */
nov_gc_pop(&heap, &frame);
```

Frame storage, slot-address tables and slots must remain live and unmoved until
pop. Frames pop strictly LIFO, including early returns, break/continue cleanup,
and all C boundary exits. Registering the same record twice is an error. Root
records belong to one heap; cross-heap registration/reuse while active is forbidden.
Global registrations use the same slot/table rules with
`nov_gc_register_globals` / `nov_gc_unregister_globals`, support arbitrary removal
order, and must be removed before their C storage goes away. The same slot may
appear in multiple tables. Mutating a slot updates the root immediately; no write
barrier is required in this stop-the-world single-threaded collector.

Every allocation is a potential collection safepoint, including a malloc failure
retry. Root **all** live managed values before it: arguments, callees' managed
parameters, earlier evaluated arguments, partially initialized parents, locals,
and return temporaries. Evaluate allocating expressions in separate C statements;
never depend on C argument evaluation order. A newly returned object is safe only
until the next allocation/explicit collection: put it in an already registered
slot or a field of a rooted object first. The caller must root allocating-call
arguments before entry; a callee cannot rescue an argument already collected by
another argument's evaluation. A callee must transfer its result without an
intervening safepoint after popping its own frame. Ordinary C locals and registers
are not roots. Callbacks and foreign code retaining objects require explicit root
registrations spanning their entire retention period. `longjmp`, exceptions and
foreign unwinding across active frames are unsupported.

Only NULL and exact payload-base pointers owned by the same heap are valid in
managed root slots/traced fields. Interior pointers, tagged pointers, foreign
pointers and stale pointers are unsupported there. Local array-element borrowing
uses typed C pointer handles and target snapshots, backed by rooted stable owners
and normalized indices. Static checks exclude conflicting owner access until the
last live use. These internal handles may survive a safepoint only with the
managed backing retained by owner roots; never put an interior pointer in a root
table. Borrowed references cannot escape; there are no runtime generation checks.
Invalid pointers encountered during tracing panic before being dereferenced. This is not a memory-safety boundary: unregistered dangling
roots, malformed metadata, cross-heap root record reuse and use-after-free outside
tracing remain caller/compiler errors. A stale pointer whose address has been
reused cannot be distinguished from a current allocation.

## Explicit local and parameter reference capabilities

The source contract uses readonly `&T` and mutable-pointee `&mut T`, not `&const T`.
For whole-local loans, `&a` infers the mutable-pointee form iff binding `a` is
mutable; array-element loans instead use `[]mut T` versus `[]T` access. An explicit
`let p: &T = &mutableOwner` downgrades to readonly. Binding mutability is separate:
`let p = &a` cannot rebind, but `p.* = value` is valid for `&mut T`; `let mut p`
permits `p = &b` with the same exact reference type (including any explicit
readonly annotation). Rebinding works across `if`, `match`, short-circuit
expressions, nested blocks and loops, including conditions, continuation and
exhaustion paths. The static proof merges possible targets per CFG, with slot
kills and NLL snapshot liveness. Conflicting owner reads, writes or storage
invalidation are blocked if any possible live alias targets that owner. Readonly
loans may overlap other reads; mutable loans require exclusive access. Conservative frontend owner sets may overreject
target-sensitive iteration.

Newly borrowed owner storage must be in the same or an outer lexical scope
relative to the reference binding. An outer reference cannot bind to an inner
owner, even if that reference is unused afterward.

All pointee reads/writes are explicit: `p.*`, `p.*[i]`, `p.*.field`, `p.*()` and
`p.* = value`. No autodereference exists. `loop &item in items` yields a scoped
reference accessed via `item.*`. `@TypeOf(p)` inspects the compile-time reference
descriptor and renders canonical names such as `&u8` / `&mut u8`; it does not
read the target. `@TypeOf(p.*)` remains unsupported by the bounded binding query.

Runtime reference handles lower to typed C pointers. Unit-typed IR
`reference_parameter` and `reference_argument` capabilities carry reference
descriptors without becoming ordinary first-class reference values. Internal Nov
C prototypes use `const T *` for readonly and `T *` for mutable references; these
prototypes are not a source-level foreign ABI. `@[extern]` / `@[export]` reference
parameters and results remain forbidden. A load snapshots the current target
before dereference RHS effects. Thus rebinding `p` inside the RHS of `p.* += ...` does not redirect
the pending store: it updates the old pointee. Explicit reads still yield child
values with normal shallow semantics, including shared array handles; borrow creation
itself does not clone/allocate its target.

`borrow_start.path` projects ordinary struct fields after selecting a local owner
or normalizing an array-element index. IR validates the entire path and its final
reference child type; tagged payloads and non-record intermediate values reject.
The backend indexes array storage with the outer element's stride before applying
field offsets. Root ownership and NLL protection still cover the whole record or
array object, not disjoint fields. Field pointers are never independent GC roots:
the enclosing rooted stack value, captured cell or array backing retains managed
children. Rebinding snapshots and reference parameters use the projected type.
Indexed borrows carry `borrow_start.array_snapshot`, a rooted array load taken
immediately before the reservation. Index-side effects cannot redirect the target;
the reservation still names the lexical owner for scope and lifetime checking.

Static NLL/CFG checks keep the captured target loan live through compound RHS
evaluation and the final store. Rebinding to a different owner can work, but a
new borrow of another element of the same array still conflicts with the live
compound's whole-owner loan; no element disjointness is inferred. Ordinary
rebinding after the last use works. Stable owner slots and normalized indices
support the handles, while owner roots retain managed backing for all live target
snapshots under the existing root discipline. Bounds checks are unchanged.
Interior pointers are never traced as GC roots. There are no runtime
generation/reference-validity checks.

Functions, callbacks, closures, inferred generic functions, methods and pipes may
accept reference parameters. Calls use `f(p)`, `f(&local)` or `f(&array[index])`;
`f(p.*)` passes an ordinary child value instead. Mutable arguments may weaken to
readonly for the same child type, never the reverse. Function/callback types
remain invariant. Formal reference bindings cannot rebind, but mutable-pointee
`.*` writes and forwarding to compatible reference parameters work. Method
receivers retain existing by-value semantics.

A `reference_argument` snapshots a typed pointer before later arguments execute;
`call(p, later)` still receives the old target if `later` rebinds `p` to `&b`.
The caller retains that
snapshot's loan and stable owner roots throughout remaining argument evaluation
and the entire call, including nested forwarding. Managed backing is retained by
caller owner roots, not by tracing the interior argument pointer; reference
parameters are not themselves managed roots. Callee mutation updates rooted owner
storage under the existing root discipline. Multiple readonly reference arguments
may alias, including `f(p, p)` / `f(&a, &a)`; overlapping arguments reject if any
requires mutable access. Whole-array loans do not infer element disjointness. Unsafe owner changes in later arguments
reject. Whole-program alias/call-effect proof permits cloned/unrelated writers
and rejects true source writes. Nested unknown hooks and unresolved effects remain
conservative; acceptance of every safe call is not promised.

Copying (`let q = p`), returning, storing, capturing and reborrowing references
remain rejected. Reference types are not storable array elements, aggregate
fields/payloads, constants or results. Nonlocal/temporary/void
owners and references to references remain unsupported. Passing or returning `p.*`
is an ordinary child-value operation, not reference escape. No manual memory
management, pointer arithmetic, null references or unsafe dereference is added.

**Accepted roadmap:** passing references is delivered with call-scoped loans and
caller-held owner roots. Returning and storing references, ordinary copying,
capture and reborrowing remain **not implemented**. Escape requires extended
lifetime/referent tracking across frames and managed aggregates.
Managed referents must stay GC-retained for every live reference; owner replacement,
resizing or lifetime end must be statically prevented or safely invalidate affected
references, never expose dangling storage. The current local owner-slot scheme
alone does not implement escaping-reference lifetimes. Future representations,
tracing and invalidation checks must satisfy that contract before escape is enabled.
Broader raw-pointer and managed-FFI proposals remain separate. See
`tests/references.nov`, `tests/reference-rebinding.nov`,
`tests/reference-parameters.nov` and the root README
for the source-facing contract.

## Closure environments and shared cells

When a program contains closures, internal function values carry a
code pointer and a real `void *env` field. Only `env` is traced; ordinary functions
use adapters with NULL environments. The Nov function type and scalar foreign
ABI are unchanged; function-valued foreign boundaries remain unsupported.

Environments are repeated arrays of real `void *` fields, rooted before any
capture allocation. Immutable captures use typed snapshot boxes with shallow
inline values and shared array handles/string descriptors. Mutable captures point to shared typed
cells: the defining local and all closures access the same GC allocation, never a
stack address.
Ordinary reads of mutable captures also copy values shallowly; array results share
object handles. Static alias proof controls conflicting access, not eager detachment.
Descriptors trace the managed fields of each box/cell, including nested record
owners, array backing, strings and function environments. Cells created in loop
iterations are distinct allocations. Unreachable environment/cell cycles are
collected normally.

Captured parameters, callee snapshots, closure results, environments under
construction and boxed locals all follow the root discipline above. Copying a
function value shares its environment without allocation. Borrowed capabilities
cannot be captured; calls while shared captured storage is borrowed are rejected
conservatively until effect summaries can establish disjoint access.

## Collection, OOM, shutdown

Tracing is iterative with intrusive gray links and allocates no memory, even if
the host allocator is exhausted. Sweep also allocates nothing. Pointer validation
currently uses a linear object-list lookup: worst-case tracing is quadratic in
live graph size. This deliberately small foundation is not a performance claim;
a future address index must preserve tracing's OOM guarantees. Collection runs at
a byte threshold or on allocation failure; malloc is retried once after collection.
`collect_every_allocation` enables deterministic stress. Heap counters are internal
test/diagnostic accounting (header plus payload bytes), not language semantics.

Remove all frames and global registrations, then `nov_gc_shutdown` frees all
remaining allocations without tracing; repeated shutdown is harmless. No atexit
hook or finalizer runs. Allocation after shutdown starts a fresh heap. Panic exits
the process and does not attempt heap shutdown. `NOV_GC_MALLOC` and `NOV_GC_FREE`
may be defined together before inclusion for testing; they must be malloc/free
compatible, fundamentally aligned and nonreentrant. No hook may reenter the heap.

`zig build test` compiles/runs `gc_test.c` with pinned `zig cc`, strict C11 warnings,
`-O3`, and fatal UBSan, including failure-injected allocations and panic subprocess
checks. GCC can run the same harness with the identical flags. The harness counts
outstanding host allocations to check deterministic cleanup.

## Generated floats

`f32`/`f64` are inline scalar C `float`/`double` values, including in arrays,
record fields, active union payloads, function signatures and closure captures.
Native `float` aliases `f32` on 32-bit targets and `f64` on 64-bit targets.
Both widths are supported by the scalar extern/export ABI. They introduce no GC
roots or managed pointer fields; existing shallow value boundaries, closure
sharing and stringify-hook behavior are unchanged.

Generated C guards IEEE storage widths, binary radix, subnormal support and
`FLT_EVAL_METHOD == 0`, rejects fast-math and disables FP contraction. Embedding
assumes the C numeric locale and normal round-to-nearest rounding environment.
Float arithmetic/comparisons and array membership use IEEE semantics: division by
zero yields infinity/NaN rather than an integer panic; NaN is unequal and
unordered, while positive/negative zero compare equal. Literals round directly to
target width, diagnose finite overflow and support subnormals/underflow.

Direct printing, interpolation and nested default formatting share round-trip-safe
`%.9g` (`f32`) / `%.17g` (`f64`) output, normalizing `nan`, `inf`, `-inf`, `-0`.
This is not shortest-decimal formatting. Float formatting may allocate strings
through the existing managed string path, but float leaves themselves are untraced.
`f16`/`f80`/`f128` and float match subjects remain deferred; remainder, bitwise
operations, ranges and indices remain integer-only. See the root README's
[float contract](../../README.md#floats) and `tests/floats.nov`.

## Generated nominal value structs

Bounded plain/generic records use inline C value structs, not GC allocations for
the records themselves. Fields support bool/integer/float/rune/enum scalars, immutable
`nov_string`, acyclic nested records and arrays of supported elements. Record arrays
and struct payloads of unions may contain these array-bearing records. Nested
arrays and direct union/function record fields are supported. Layout cycles
(including through arrays) and managed foreign retention remain unsupported. Aggregate depth
is bounded at 128, counting nested array edges.

Ordinary value boundaries copy records and active union payloads inline and
shallowly. Array fields share stable object handles; strings share immutable
descriptors and functions share environments/captured cells. Ranges copy bounds
and inclusivity by value. Reads, constructors, by-value receivers, arguments,
returns and captures do not implicitly detach array fields. Effectful evaluation
retains snapshots of values/handles, not recursively independent backing.

Explicit `@clone` graph-copies reachable arrays through records and active union
payloads with one memo, preserving repeated aliases. Helpers root both source and
partially cloned output across allocations and collection/retry. Ordinary transfers
do not use these recursive helpers. Direct array/union/function union payloads
are supported; references remain nonstorable. Array defaults materialize separately
per constructor rather than sharing one prebuilt default object.

Constructor-field shorthand `Type.[width, height]` is an ordinary same-name
scoped read at the exact expected field type, not an ownership transfer.
Contextual `let p: Type = .[width, height]` uses the same bare-name rule; old dotted
shorthand `Type.[.width]` is rejected. Inferred all-bare `.[x, y]` is positional,
while an explicit assignment plus bare names is named. Contextual named entries
map to the expected layout regardless of source order. Mixing
explicit fields preserves source order; omitted defaults follow supplied fields.
Imported types and generic aliases use the same path. Ordinary and borrowed-value
reads copy array handles shallowly; immutable captures retain handles and mutable
captures share cells. Explicit constructors use `Type.[field = value]`; contextual named
`.[field = value]` keeps the expected type and scalar/array literal defaults.
Anonymous named `.[a = 1]` and positional `.[1, "a"]` values use the same shallow
copy/rooting and closure-field sharing rules. Structural identity is ordered names
and canonical exact types, distinct from nominal types. Even homogeneous `.[1, 2]`
is a struct, not an array. No tuple access/destructuring, mixed entries, anonymous
unions/enums or new `use`/`pub` syntax are introduced. Union/enum payload grammar,
array indexing and slicing are unchanged. Nominal debug output stays `Type[ ... ]`
/ `Empty[]`; anonymous output is `.[ a: 1 ]` / `.[1, a]`, independent of source
constructor spelling. See `tests/constructor-shorthand.nov` and
`tests/anonymous-structs.nov`.

The emitter predeclares instruction/slot/merge storage at function scope,
zero-initializes it, and roots actual string-owner and array-header pointer fields,
flattened through inline records and parameters. Repeated element maps trace header fields
inside record elements; each backing allocation traces its own elements. Skipped
branches therefore contain initialized NULL roots. No `T **` cast, string byte
pointer or derived interior address is traced. Record/element loans retain their
existing stable owner-slot/index representation: no field-specific loan form is
added. Whole-record/record-element loans support array-field replacement/append;
indexed array-field updates through these loans remain unsupported.

Nested mutable-local field paths support replacement, append and indexed updates.
Append/index updates retain the evaluated target object before index/RHS effects
and mutate it; rebinding the field does not redirect the pending update or cause
snapshot writeback. A terminal index/RHS skips the pending update. Borrowing and GC do not introduce
implicit mutable receivers. Allocation retry, panic, shutdown and immutable-string
contracts apply unchanged.

### Shared transfers and deferred performance work

The earlier last-use transfer proof is not the production array ownership contract:
ordinary boundaries share handles regardless of last use. Runtime payload validity
checks and precise rooted destinations remain required. Dead temporary roots can
retain objects until slot reuse/function exit; early root clearing is not implied.
Explicit graph clones can still allocate recursively.
Append still allocates fresh backing in the same header and repeated builders can
be quadratic; capacity reuse and amortized growth are not promised.

Whole-program static proof covers aliases, callable effects and traversal loans
after all top-level and child bodies are available. Value iteration yields shallow
element values and protects its source graph; reference iteration roots the
evaluated object and index, independent of later variable rebinding. Source writes
from callbacks reject, while writers to cloned/unrelated objects are allowed.
Implicit formatting/equality/extrema hooks protect traversal loans too; nested
unknown hooks remain conservative. Diagnostics identify the originating source.
The large struct/union reference-callsite audit remains pending.

Capacity reuse/APIs, stack promotion, `Seq`, `@move`, truncation and final slice
views remain deferred. COW is an unaccepted proposal, not the implementation;
reference counting and broader optimization are not delivered. `defer` remains postponed.

## Generated storable-value arrays

Arrays support every existing storable runtime type: bool, integer, rune, string,
enum, finite acyclic record, existing tagged union, function/closure, nested array
and inferred integer range, plus `f32`/`f64`. `void` and compile-time `type` are
not storable. Semantic integer widths extend through 128 bits, but reachable
backend leaves and function signatures still require 8/16/32/64-bit widths; native
`int/uint` retain their pointer-width contract. There is no new range annotation
syntax. Storage support does not grant equality, membership or printing: enums
retain exact nominal equality/membership alongside existing scalar/string support;
records, unions and nested arrays compare structurally when their contents are
comparable, with nominal equality hooks. Functions, references and ranges have no
default equality/membership. Arrays
print recursively when their elements are printable, using scalar/default aggregate
formatting or exact `(SelfType) -> str` container methods marked `@[stringify]`.
Marked converters override a value at any depth and stop recursion; malformed or
inaccessible marked methods reject rather than falling back. Cross-file converters
require `@[public]`. An unmarked `toString` is an ordinary callable method, not a
printing hook.

Source-level `@len(values)` returns an array's element count as native `uint`,
not its byte size or capacity. It accepts an array, string or finite bounded
integer range expression, not a record with a field named `len`; real record
fields retain ordinary field access. Synthetic `.len` properties stay removed.

For ranges, length is an O(1), allocation-free cardinality calculation returning
native `uint`, independent of endpoint width. Reversed ranges count 0; otherwise
exclusive counts are end-start and inclusive counts add 1. Arithmetic must
handle signed cross-zero spans without signed overflow and widen narrow domains
before counting (full inclusive u8 is 256). A count exceeding `UINTPTR_MAX`
panics `range length overflow` in every execution mode, rather than wrapping or
truncating. Compile-time-known global initializer overflow diagnoses at compile
time. This count limit does not restrict otherwise valid finite iteration.

The operand evaluates once; inline endpoints evaluate once left-to-right.
Stored, passed and returned ranges retain their copied bounds/inclusivity, and
generic length helpers specialize for the concrete operand type. Type-query
operands are checked but not executed and `@TypeOf(@len(...))` yields native
`uint`. Unbounded range length is rejected. Semantic 128-bit integers do not
extend the existing reachable backend width support beyond 8/16/32/64 bits.

The array representation is a one-word `nov_array` handle to a stable managed
header containing a traced backing pointer, length and capacity.
The emitter declares this type for any transitively reachable array type, including
arrays nested in callback parameter/result signatures. Signature-only callback
uses need neither the GC helpers nor root frames; unreferenced pooled types emit
nothing. Runtime emission and function rooting instead depend on direct managed
parameters, results, or instruction values.
Headers and backing storage are managed. Each nonempty backing has an exact descriptor
of `cap * sizeof(element)` bytes and element alignment. Scalar elements have zero
pointer fields; managed elements use owned expanded pointer maps over the entire
zero-initialized capacity. Maps trace actual string owners, nested-array headers,
closure environments and managed record/union payload fields, never code pointers,
static byte pointers or interior addresses.
Empty backing may be NULL, but each fresh empty array has its own allocated
header identity. Size addition/multiplication are checked before allocation;
self-append shallow-copies rooted inputs into new backing published in the same
header. Ordinary handle copies do not allocate. This is neither COW nor an
amortized-growth optimization. Bool elements are ordinary C bool objects, not bit-packed.

Typed IR owns literal operand lists and represents clone, len, index, slice,
replacement and append explicitly, with exact element/index/result types and region privacy.
Ordinary array boundaries share handles; returns transfer rooted handles without
an intervening safepoint after popping the callee frame. Helpers rely on rooted
input headers and root replacement backing across allocation. Explicit graph
clones may allocate recursively.

The emitter predeclares every managed instruction result at **function scope**,
initializes all managed pointer fields to NULL, and pushes one frame containing
actual array-header and string-owner slots, including managed parameters, before executing
any body instruction. No typed-pointer-to-void-pointer slot casts are used.
Locals, prior arguments, branch merges, snapshots and return values thus remain
rooted across all allocations, including retry collection. Slots outlive nested
blocks and loops: break/continue leave the function frame registered (no nested
root record exists to dangle), and every explicit/fallthrough return pops it.
Retention is conservative: an instruction slot retains its previous iteration's
backing until overwritten, and unused temporary slots survive until return.

Program main shuts down the heap on normal completion; panic still exits without
heap cleanup as above. Library emission's host owns lifetime/shutdown; the managed
C ABI is internal, not an approved FFI. Single-threading and no foreign unwinding
across frames remain requirements. Tests run generated programs with collection
on **every** allocation, injected allocation failures/retries, strict C11/UBSan,
-O0 and -O3 bounds checks, argument-order effects, nested loops and early returns.

Source slicing now lowers to readonly `array_view_slice`, retaining the owner
header without allocating element storage. The legacy copying `array_slice` IR
operation remains for internal/source-free regression fixtures; ordinary syntax
never selects it, regardless of expected type. Explicit `@clone(view)` is the
owned-copy boundary; see [Readonly array views](#readonly-array-views).

Bounds have exact native signed `int` type, with negative values relative to
length and omitted start/end defaulting to 0/length. `..` is exclusive. For `..=`,
an explicit end is normalized, required to be below length, then incremented by
1; an omitted inclusive end means through length without incrementing. Require
`0 <= first <= exclusive_end <= len` after normalization, with no clamping.
Adjacent reversed inclusive bounds can be empty. Empty `[..]` / `[..=]` work,
but empty `[..=0]` panics. Invalid bounds panic `array slice out of bounds` in
every runtime mode. Known-data global slices are supported; reached invalid
bounds reject at compile time. `@TypeOf` validates types without effects or
out-of-bounds evaluation.

Slice expressions are readonly views, not writable lvalues. References use
explicit `r.*` slicing; direct literal suffixes such as `[1, 2][..]` work.
`std.array.reduce` traverses its borrowed tail without copying it. See
`tests/array-views.nov`, `tests/array-slices.nov` and their CLI gates.
String slicing remains an immutable shared-owner byte window indexed by scalars.

Mutable/escaping array views, array truncation APIs, length growth initialization,
general pointer elements and managed FFI remain deferred. Local references and
call-scoped reference parameters are delivered; returning and storing references
remain accepted but unimplemented, as described above. These are not general
storable aliases.
Direct chained indexed writes, record-field writes through computed elements and
arbitrary computed-base writes remain unsupported. Existing scoped stable-owner
loans allow supported nested-array element updates and replacement; no new borrow
syntax, reborrows or escaping capabilities are added.
Managed elements and array-valued record fields use precise element maps and
shallow handle transfers; explicit clones use recursive graph-copy helpers.
See `tests/storable-arrays.nov` for the element matrix. The large struct/union
reference-callsite audit is still pending, not a delivered validation claim.
Broader optimizations remain paused; `defer` remains postponed. Namespace `use`
syntax remains undecided and its unfinished work stashed, not implemented.
See the main README for delivered source syntax and copy/evaluation contracts.

## Generated immutable strings

Source-level `@len(text)` for a `str` scans UTF-8 without allocation and returns
its Unicode scalar count as native `uint`, not bytes or grapheme clusters. The
internal byte length and real C fields below are unchanged by this source builtin.

`nov_string { void *owner; const unsigned char *data; uintptr_t len; }` separates
traced ownership from byte access. Literals use read-only static C bytes, explicit
lengths and a NULL owner: foreign/static data is **never** submitted to tracing.
Concatenation checks native length addition and size limits before allocation,
then uses an exact `len`-byte, byte-aligned, zero-pointer descriptor. Empty results
need no allocation. Both operands are rooted by the caller while allocation may
collect or retry. Only the result owner is mutable inside runtime construction;
Nov never exposes byte mutation. No NUL terminator is required or inspected.

String parameters, results, local slots, snapshots and branch merges share the
view without clones. Function root tables contain actual `void *owner` slots for
strings (and `void *data` for arrays), initialized before frame registration.
Returning a view pops the frame without an intervening safepoint, just like arrays.
Immutable literal-only globals require no GC registration or eager initialization.
The internal C ABI trusts lengths and valid UTF-8; it is not a checked foreign API.
UTF-8 validation occurs at literal checking and byte-to-string conversion;
concatenation preserves it.

### Copying between strings and bytes

IR `string_to_bytes` (`@stringToBytes`) copies a string's exact byte view into
independent `[]u8` backing. IR `bytes_to_string` (`@stringFromBytes`) strictly
validates the entire byte array or the selected `array_view` window of unsigned
8-bit elements, then copies those bytes into an independent immutable string owner.
The owned-array helper remains `nov_bytes_to_string`; view operands use
`nov_byte_view_to_string` directly, without materializing a temporary owned array.
Both share the same strict validator and exact-length copy implementation.
The helpers in `string_bytes.h` preserve embedded NUL and do not add a terminator,
normalize Unicode, or reuse input storage. A string subview copies only its view,
not the owner's prefix or suffix. Empty byte arrays and byte views decode to an
empty string without allocation or dereferencing their data pointers. Encoding an
empty string still allocates a distinct stable array header, with no byte backing.

The strict primitive rejects stray continuations, illegal leads, truncated
sequences, overlong encodings, surrogates, and code points above U+10FFFF with
`panic: invalid UTF-8`. Validation precedes its output allocation, including for
direct builtin calls. The public `std.string.fromBytes` first validates in Nov
and returns `.err[Utf8Error.invalidUtf8]` for malformed input without entering the
primitive. That recoverable error is not an OOM guarantee: ordinary argument
evaluation can still allocate and fail before validation; ordinary
array handle snapshots themselves do not allocate.

Each conversion allocates exact-length byte backing with no traced fields;
string-to-bytes also creates a stable array header, with capacity equal to length.
Array size and GC allocation overflow/OOM checks apply normally. Generated callers
root string-owner or array-header operands (including a view's `object` owner,
not its interior pointer) and zero-initialized output slots. Incoming view
parameters are rooted before any allocation, as are instruction-local views;
view roots retain both the stable header and its backing through collection and
allocation retry. View offsets and lengths are checked against the owner length
using subtraction before any pointer arithmetic; empty NULL views never perform
pointer arithmetic. Only the selected window is validated: malformed bytes
outside it are irrelevant, while scalar fragments at either window edge panic.
Generated helper demands include only the conversion directions/operand shapes
actually used, so owned-only and string-to-bytes-only programs need no view type
or view conversion helper. Element-layout descriptors are demanded only by
operations that use them; an in-place `array_set` does not demand one. The runtime
defaults to the owned helper API for
standalone C inclusion without explicit demands. Array construction
helpers root intermediate backing across header allocation. There is no safepoint
between a helper's return and installing its returned owner/header in a rooted slot.
Internal C callers must follow the same discipline and must supply valid buffers/lengths;
UTF-8 checking does not make this a checked foreign-memory API.

Neither conversion can be elided into input storage, even for single-use input.
Each conversion creates independent storage; later array transfers and snapshots
share its stable handle without a last-use ownership proof.

Source-free generated-C tests exercise the actual stdlib at O0/O3 with collection
on every allocation, retained results, managed subviews, mutation isolation,
recoverable errors, empty inputs, and OOM. Differential tests compare Nov's
validator and a test-only panic-catching copy of the strict runtime helper against
Zig's UTF-8 validator across exhaustive byte-pair and continuation-boundary
families, including prefixes containing NUL and completed multibyte sequences.
The ordinary stdlib path keeps its real panic behavior; separate direct-IR tests
assert the primitive's actual panic text on malformed inputs. Direct source-free
view tests also compile with strict warnings and UBSan at O0/O3, covering nested
offsets, Unicode and NUL, truncated windows, invalid bytes outside valid windows,
bounds overflow, empty NULL/end windows, source-mutation isolation, rooted
incoming parameters, forced collection, allocation retry, and OOM.

Printing uses checked `fwrite` lengths, including NUL; first printing switches
Windows stdout to binary mode. The host must not change stdout mode while using
the emitted printing helpers. Library hosts remain responsible for the final
stdout flush and heap shutdown.

Validation includes strict generated-C compilation for Windows. Windows binary
stdout behavior has not been runtime-tested on Windows; the byte-output execution
tests currently run on the native host.
