# Memory and value semantics implementation plan

## Approved replacement: owned arrays and moves

This section supersedes the shared-alias language contracts below. The compiler
still implements the previous model; this replacement is approved but not yet
implemented. Do not remove its safety checks or change only the syntax while
leaving implicit shared ownership active.

- `[]T` is an owned growable array, not a freely copyable shared handle.
- `let b = a` transfers a non-copyable value to `b`; using `a` afterward rejects
  until valid reinitialization. Ordinary owned arguments and returns transfer
  ownership too. `@clone(a)` explicitly creates independent storage.
- Scalars, enums, ranges and immutable `str` remain cheaply copyable. Structs and
  unions containing owned arrays follow move semantics, so copying an aggregate
  cannot silently recreate array aliases. Do not change semantics based on size.
- Remove `[]mut T`. Mutation of owned storage requires a mutable owner binding;
  `let items: []T` cannot mutate elements, while `let mut items: []T` can mutate
  elements or replace the owner. Immutable binding and referent capability are
  no longer independent writable-array-handle permissions.
- `&[T]` is a shared readonly borrowed view; `&mut [T]` is an exclusive mutable
  borrowed view. Mutating through an exclusive reference/view uses its borrow
  permission, not the mutability of the reference binding. Readonly access cannot
  be upgraded to mutable access. Slicing borrows; cloning a slice owns a copy.
- Multiple readonly borrows may coexist. Mutable borrowing requires exclusive
  access, and moves/mutation must respect all still-live borrows. End loans at
  last use or scope exit; reject accesses the compiler cannot prove safe.
- Non-copyable global storage (including owned fields) cannot be moved out, even
  if replaced earlier in the function. Read/borrow it or explicitly `@clone` a
  detached owner instead. Copyable global values still copy; ordinary replacement
  remains allowed subject to live loans. Do not infer cross-call global move state.
- Ordinary indexing cannot move out a non-copyable element, even from a temporary
  array or through a selected field/readonly conversion. Borrowed reads remain
  valid; copyable elements still copy. Use `@clone(rows[i])` for a detached owner.
  A future explicit removal operation may transfer an element while maintaining a
  valid array; no removal builtin/API or uninitialized element holes are introduced.
- Built-in array `a + b` consumes both inputs. `a += b` mutates `a` and consumes
  `b`; preserve an input explicitly with `@clone`. Nested elements transfer rather
  than being implicitly cloned, including unclonable owning closures. Consumption
  enables future backing-storage/capacity reuse, but does not require it: defer
  these optimizations and retain the current backend allocation behavior for now.
- `loop item in items` consumes an owned array, even for copyable elements, empty
  input or early `break`; non-copyable elements move once per iteration. A move
  in the body also makes that item unavailable in its continuation. Strings and
  ranges remain copyable. Each by-value owned array in a zip is consumed.
- To preserve the array while getting copyable values, iterate `items[..]` (a
  borrowed view). Non-copyable elements cannot move out of a view. Use `loop &item
  in items` for borrowed access, `loop item in @clone(items)` to consume an
  independent copy, or explicitly clone individual referenced elements as needed.
- Callable arrays with the same function signature infer safe common capabilities:
  one-shot if any element is one-shot, clonable only if all elements are clonable,
  and non-copyable if any element requires a move. Borrowed callable storage remains
  unsupported. Revisit this inference with the trait/explicit-capture redesign;
  it does not introduce explicit callable modifiers or a permanent trait contract.
- Ordinary closure-valued `if`/`loop` results infer the same common capabilities
  as callable arrays. Any owning/one-shot alternative makes the result move-only/
  one-shot; cloning requires every alternative to permit it. Preserve borrow and
  exclusive-call requirements. Incompatible callback contracts and unresolved
  factory results still reject. Callable replacements may fit a more conservative
  established policy, but never upgrade that binding's capabilities or weaken its
  promises. Incompatible callback targets and added borrow requirements reject.
  Revisit this inference with the trait/explicit-capture redesign.
- Inline struct-valued `if`/`loop` results infer capabilities field by field,
  recursively through nested structs. Copy siblings stay Copy; any owning field
  makes the containing struct move-only. Callable and callable-array fields keep
  their conservative common bounds. Borrowed callable result fields remain
  unsupported, and incompatible direct callback contracts still reject.
  This fieldwise inference and the current shared function/closure type model are
  provisional. Rework them with the trait/capture redesign, likely distinguishing
  function/closure categories similarly to Rust's `Fn`/`FnMut`/`FnOnce`. Exact types,
  constraints, conversions and capture syntax remain undecided; do not treat the
  current inferred capabilities as permanent callable-type contracts.
- Keep GC for reclamation and precise roots. Ownership determines permitted
  access, not manual allocation/free. Stack promotion and capacity reuse remain
  deferred optimizations; `@move` and COW are not introduced by this approval.
- Migrate stdlib, examples and tests with the compiler. Existing readonly helper
  inputs already use `&[T]`; owned `[]T` parameters will now consume values.
  Preserve explicit readonly stringify/operator parameters and their temporary
  lifetimes without retaining hidden owner aliases.

Implementation must cover CFG moves/reinitialization, aggregate/element transfers,
argument evaluation, temporary ownership, borrowing, defaults, pattern payloads,
closure captures/callability, generic inference and effect-free type queries.
Approved capture rules for owned values: infer a readonly borrow for reads, an
exclusive borrow for mutations, and ownership transfer for consuming uses.
Closures owning non-copyable captures are themselves non-copyable. Moving an
owned capture out makes a closure callable only once; repeated calls reject.
A reusable closure returning independent arrays must explicitly clone its capture.
`@clone` must reject closures owning non-copyable captures, including when nested
inside a cloned array, struct or union. Copyable closures may retain shared
identity/environment, subject to borrow lifetimes; closures with exclusive
borrowed captures remain unclonable. Create another owning closure from explicitly
cloned captures instead. Deep-cloning a closure's owned captures into an independent
environment is deferred as an unaccepted proposal, not current behavior.
These rules also apply to helpers such as `std.fn.const(array)`. Provisionally,
escape analysis may promote readonly owned captures into owning moves when a
closure outlives their owner. Nonescaping captures retain use-based borrowing.
Borrowed inputs must not silently become owned/cloned referents. Inferred callable
capabilities and escape-based ownership are intentionally revisitable when traits
and explicit capture control are designed; no explicit capture syntax is approved.
For now, escaping closures must own their captures (or copy ordinary copyable
values). Returning closures that retain views/references remains unsupported until
lifetime/trait contracts are designed. Explicitly clone a borrowed value into owned
storage before capture when a detached snapshot is intended. This restriction does
not preclude local nonescaping borrowed closures.

Implementation staging: ownership classification first, then CFG-aware
moves/reinitialization and one-shot calls, borrow/capture lifetime integration,
then syntax/type-capability and stdlib/example/test migration together. The
existing shared-array checker remains active until the replacement proof and
migration are ready; classification metadata alone does not enforce moves.

First implementation step: `src/Ownership.zig` snapshots type-level ownership
facts using a finite fixed point. Owned arrays and containing structs/unions need
moves; readonly borrowed descriptors do not own their referents; exclusive
references cannot be duplicated. Function signatures and callable-containing
records remain value-dependent until capture-aware flow resolves them. Incomplete
layouts, invalid IDs and forged inline cycles never grant copy permission. Tests
cover ordinary/legacy writable arrays, nested and tagged layouts, borrowed arrays,
callable signatures, stale snapshots, shared layout DAGs and exhaustive allocation
failures. All three owning tests pass in Debug/ReleaseSafe, and the build test
runner discovers them (4/4 including its root). No source semantics changed yet.

The instruction CFG builder now lives in `src/ControlFlow.zig`. Borrow checking
uses it directly, and move analysis will share its branch, short-circuit, loop,
break/continue, return, panic and noreturn successors. This is a behavior-preserving
extraction, not a change to loan rules. All 45 borrow-checker tests pass in Debug
and ReleaseSafe, and all 132 IR tests pass in ReleaseSafe after the extraction.

`src/MoveCheck.zig` now proves whole-place availability from ordered read,
consume and initialize events over that CFG. It checks transfers and
reinitialization, joins only reachable predecessors, catches loop-carried moves,
and reports source-qualified use/origin spans. Copyable values remain available
when consumed; callable-dependent places require an explicit capture-aware
resolution, and metadata cannot downgrade an owned type to copyable. It preserves
same-instruction evaluation order, independent owners, zero-trip paths, fresh loop
locals, restoring continuations and terminal exits. Six tests pass in Debug and
ReleaseSafe, with exhaustive allocation failures for the linear/branch/loop
matrices; the build runner discovers 7/7 including its root. The executable
build and focused shared-array/view/field-borrow CLI gates pass (162/162 steps),
and formatting/diff checks pass.

IR functions can now own optional move-assertion tables via
`Ir.setMoveAssertions`. Publication validates the supplied places/events, copies
both tables atomically, and preserves earlier metadata on invalid input or OOM.
`Ir.checkMoveAssertions` returns qualified access/origin spans; `Ir.verify`
rechecks stored assertions and rejects use-after-move/uninitialized uses. Function
cleanup owns their allocations. Unknown callable ownership, invalid IDs/spans,
out-of-range events and copy downgrades of owned types reject. Borrow checking
still runs after the move assertions, including when the supplied tables are
empty. All 134 IR tests pass in Debug/ReleaseSafe, all 6 move-flow tests pass in
both modes, and all 45 borrow tests pass in ReleaseSafe; the build discovers the
2 new assertion tests (3/3 including its root). The executable build,
shared-array/view/field-borrow CLI gates (162/162 steps), and formatting/diff
checks pass.

These are optional lowering assertions during migration, not certification that
all IR transfers have been annotated. Unannotated functions retain the legacy
shared-array proof; merely attaching metadata does not enable owned semantics.
Before that switch, lowering must establish complete event coverage and the
connection between logical places and actual transfers/borrows.

`MoveCheck.AccessProducer` derives storage identities and availability events
from structurally verified straight-line IR. Loads and readonly handle conversions
retain the owner identity; clone results and new storage have independent places.
Owned local initialization, assignment, constructor elements, arguments and implicit
body results consume at operand evaluation, not at a later call/store instruction.
Printing, length and cloning do not consume their inputs. The producer rejects
unsupported operations (including control flow, projections, borrows, globals and
captures) and unresolved callable ownership instead of returning partial coverage.
It is opt-in and does not publish assertions or enable source move enforcement;
borrow lifetime integration and broader producer coverage remain required. This
initial straight-line producer was subsequently extended as described below.

Three producer tests pass in Debug/ReleaseSafe, covering real Nov-source moves,
reinitialization, nested array construction, return transfers, clone/read behavior,
effect-free `@TypeOf`, and argument evaluation ordering, plus exhaustive producer
allocation failures and unsupported-operation cleanup. The six CFG move tests
also pass in both modes. All 134 IR tests and 45 borrow tests pass in ReleaseSafe,
and the executable build passes. No legacy ownership checks were changed.

The producer handles branches/loops, short circuits, explicit returns,
break/continue, panic, assertions and noreturn calls using the shared CFG.
Merge results have fresh result places. Owned branch yields and loop exhaustion
yields transfer only on incoming edges that reach their merge; value breaks
consume at the break. Terminal arms do not transfer a merge result. This covers
nested owned results and outer values yielded by a single empty arm/exhaustion.
Both-empty owned branches still reject because their choices share one
indistinguishable CFG edge. Store instructions retain their unit result place,
so assignment-ending blocks participate in control flow.

Access events may name a successor. Edge events execute after ordinary events
and only on that successor; nonexistent/out-of-range/exit-sentinel edges reject.
Move assertions own and revalidate this metadata, retaining previous tables on
invalid replacement or OOM. Availability assertions remain opt-in, with no change
to legacy source or borrowing rules and no claim of complete transfer coverage.

Eight producer tests and eight CFG move tests pass in Debug/ReleaseSafe. Real
source coverage includes branch/loop moves and restoration, terminal siblings,
zero-trip paths, fresh loop locals, restoring continuations, short circuits,
owned returns and selected/nested owned results. Structurally verified IR tests
cover outer yields, empty arms, assertion publication and exhaustive allocation
failures; edge-event tests check selection, phase ordering and initialization.
The build discovers all eight producer tests (9/9 including its root). Both IR
assertion tests pass in Debug; all 134 IR tests and 45 borrow tests pass in
ReleaseSafe. The executable build and formatting/diff checks pass.

Projection reads are now covered by the opt-in producer. Copyable struct fields,
union payloads/tags and indexed elements get independent value places; owned
projections retain the whole parent's availability identity. Nested projections
and readonly handle conversions preserve that provenance. Printing, length and
cloning can read those projections without consuming the parent. Clone results
have independent owned storage; effect-free `@TypeOf` queries still emit no read.

Consuming an owned projection rejects until partial-place moves/reinitialization
are implemented. This guard covers local initialization, arguments, returns,
constructor inputs, selected yields and value breaks; readonly conversion cannot
launder a projection into a fresh owner. Field/element stores require a live parent
and consume replacement values; updating a field cannot restore a moved parent.
These are staged availability checks, not a complete borrow/lifetime proof or a
change to source semantics. Owned pattern-payload consumption remains incomplete.

All 12 producer tests and 8 CFG move tests pass in Debug/ReleaseSafe. Four new
projection tests cover real-source field/index/payload reads, independent scalar
copies, explicit clones, mutation, whole-parent moves, and conservative rejection
of partial transfers. Structurally verified IR checks projected provenance,
assertion publication and exhaustive allocation failures. All 134 IR tests and
45 borrow tests pass in ReleaseSafe; the build discovers all producer tests
(13/13 including its root), and executable/formatting/diff checks pass.

Partial-place proof foundation: move assertions can describe canonical struct
field trees. Parents precede children; duplicate sibling fields, invalid paths,
wrong field types and independent child initialization flags reject. Moves and
replacement initialize/consume the selected subtree. Reads require the selected
subtree and direct ancestors to be live; address-only navigation allows access
to unaffected siblings. Field replacement can restore a moved field, but cannot
write inside a wholly moved ancestor. Root initialization is inherited by fields,
including descendants discovered later or interleaved with unrelated roots.

This foundation is not yet emitted by the source producer. All 10 CFG move tests
pass in Debug/ReleaseSafe, covering nested/sibling moves, restoration, branches,
loop continuation/break and malformed forests, with exhaustive allocation failures.
All 3 IR assertion tests pass in Debug, all 135 IR tests and 45 borrow tests pass
in ReleaseSafe, and the 12 producer tests and executable build pass in Debug.

The producer now emits canonical struct-field places, including nested store
paths. Intermediate loads/owned field projections navigate by address; actual
whole-value reads/consumes still require every field. Copyable field results are
independent values. Transfers can move individual struct fields, preserve sibling
access, and restore them via replacement across branches/loops. Nested replacement
restores descendants; full-parent moves still block field writes. Array/union
projections preserve their conservative transfer restriction through struct fields
and readonly conversions rather than laundering ownership. The producer now takes
the verified IR explicitly to resolve field layouts.

All 13 producer tests and 10 CFG move tests pass in Debug/ReleaseSafe. Source
cases cover repeated/nested field moves, scalar siblings, whole reads/clones of
partial records, field/parent restoration, branch joins, loop backedges/breaks,
selected yields, value breaks and argument evaluation. Verified IR/OOM tests also
cover mixed whole/field uses of one retained SSA load and published field proofs.
All 135 IR tests and 45 borrow tests pass in ReleaseSafe; producer discovery passes
14/14 including its root, and the executable build passes. Borrow integration and
retained-snapshot identity across replacement still need work; no source switch
or removal of existing checks has occurred.

Retained owned loads now carry separate availability/version tokens, not extra
runtime owners. Local/field replacement invalidates earlier snapshots of the same
root; source reinitialization cannot revive them. Fresh loads get fresh tokens.
Projection/readonly provenance and selected-edge yields retain token checks;
independent scalar copies and cloned results do not. Invalidation can repeat
without requiring an already-dead snapshot to be live. Field replacement currently
invalidates retained snapshots of its entire containing root conservatively;
path-sensitive lifetime/snapshot refinement remains deferred to borrow integration.

All 15 producer tests and 10 CFG move tests pass in Debug/ReleaseSafe, including
source evaluation-order cases and verified-IR/OOM stale/fresh/mixed-use snapshots.
All 135 IR tests and 45 borrow tests pass in ReleaseSafe; build discovery passes
16/16 including its root, and executable/formatting/diff checks pass. These remain
opt-in proofs and do not change legacy source semantics.

Approved capture-cloning decision: reject cloning closures that own non-copyable
captures rather than sharing their environment. This also applies transitively to
cloned aggregates containing such closures. Copyable closures retain their existing
sharing behavior without extending borrow lifetimes; exclusive borrowed captures
cannot be cloned. Enforce this with capture-aware ownership during migration;
the current signature-only classification cannot establish closure cloneability.

Deferred, unaccepted alternative: recursively clone a closure's owned captures into
an independent environment. This may replace the rejection rule later; do not
implement it or silently duplicate exclusive borrowed captures.

Capture inference foundation: `AccessProducer.initFunction` maps repeated
capture instructions to canonical storage. Immutable capture-to-local transport
is not a user move. `MoveCheck.CaptureSummary` infers copied/shared/exclusive/owned
capture modes from supported closure-body accesses, including nested fields and
mutation. Consuming non-copyable captures marks the closure move-only and one-shot;
owned/exclusive captures disallow cloning. These eligibility facts remain
conditional on a separate borrow/lifetime proof. Unknown captured callable state
rejects rather than receiving copy permission.

Array element replacement now preserves its owner's identity in this analysis;
writing that in-place result back to its source is transport, not an owning copy.
This prevents both spurious owning capture inference and hidden array duplication.
Three new capture tests cover real source modes, clones versus returns, scalar and
array/field mutation, mixed captures, canonical repeated captures, unknown callable
captures, verified assertion publication and exhaustive allocation failures.
All 18 producer tests and 10 CFG move tests pass in Debug/ReleaseSafe; all 135 IR
tests and 45 borrow tests pass in ReleaseSafe. Producer discovery passes 19/19
including its root; executable/formatting/diff checks pass.

This does not yet resolve callable values at closure creation/call sites or enforce
one-shot calls and owning-closure clone rejection in source programs. Transitive
captured closures/aggregate clone eligibility, capture lifetimes and creation-time
owner transfers still need integration; no legacy checks have been removed.

Callable storage prerequisite: ordinary function-valued locals and parameters
now receive stable IR slots. Alias declarations emit load/store boundaries rather
than invisibly reusing one SSA handle, making future callable moves observable.
Generic template carriers retain their existing handling. This preserves current
runtime sharing and does not enable closure ownership enforcement. Aggregate
fields containing callables still need capture-aware transfer integration.

The new storage/OOM test and all 10 inferred-closure tests pass in Debug/ReleaseSafe.
All 18 producer tests pass in both modes; all 4 callable-flow tests, 135 IR tests
and 45 borrow tests pass in ReleaseSafe. A focused generated-C alias/parameter/
clone regression passes O0/O3 with forced GC, and the executable build passes.
The broader existing `closures snapshots shared escaping cells nested functions
and forced GC` fixture is currently rejected for writing through `a: []int`
(`immutable_assignment`); it was left unchanged rather than fixing unrelated
fixture capabilities in this step.

Known-callable integration: the producer now resolves free functions and known
closure values through immutable local storage. Creation transfers immutable owned
captures and copies ordinary scalar captures; owning closures/aliases move, and
one-shot calls consume their receiver at evaluation before later arguments.
Repeated calls reject across branches/loops, while fresh loop-local closures and
copyable closures remain reusable. Direct clones of owning closures reject with
`UnclonableClosure` in this staged API. Capture summaries now also check body
availability, rejecting bodies that consume one capture twice.

Type facts separately record recursive callable-containing clone layouts without
changing their transfer classification. Cloning aggregates containing unresolved
callable state rejects, rather than bypassing owning-closure restrictions. Borrowed
environments, owned captures in mutable shared cells, nested closure creation during
capture inference, callable rebinding/merges, unknown higher-order parameters and
callable returns remain unsupported. Nested inference rejects rather than recursing
without a bound; these restrictions do not approve new capture or lifetime rules.

Three new callable producer tests cover real-source creation/aliases, one-shot CFG
calls, receiver/argument ordering, copyable clones, conservative failures, published
IR assertions and exhaustive allocation failures. All 21 producer tests and 10 CFG
move tests pass in Debug/ReleaseSafe, and all 3 ownership-fact tests pass in both
modes. All 135 IR tests and 45 borrow tests pass in ReleaseSafe; producer discovery
passes 22/22 including its root, and executable/formatting/diff checks pass.
Source enforcement remains disabled until general callable flow, borrowed-capture
lifetimes and mutable-environment migration are integrated.

Compatible callable-flow integration: rebinding and branch/loop result merges
now accept different known targets when their transfer, one-shot and cloning
policies agree. Rebinding initializes the destination owner and invalidates retained
snapshots. Selected result edges transfer the appropriate environment; terminal
arms do not. This permits restoring a consumed callable, independent old/new
owners, fresh loop replacements and compatible copied/owned result merges.

This is deliberately not general per-path callable target flow: a slot or merge
must have one uniform ownership/callability policy. Mixing copyable and owning
environments, unknown targets, callable parameters/returns, borrowed environments
and mutable captured cells still reject staged analysis. A later assignment cannot
grant earlier one-shot values copy/reuse permission. Compatible copied closures
remain reusable/clonable; owning merged closures remain unclonable.

Three new tests cover source rebinding, CFG restoration/zero-trip paths, independent
aliases, selected/nested/terminal branch and loop results, mixed-policy rejection,
verified publication and exhaustive allocation failures. All 24 producer tests and
10 CFG move tests pass in Debug/ReleaseSafe. All 135 IR tests and 45 borrow tests
pass in ReleaseSafe; producer discovery passes 25/25 including its root, and the
executable/formatting/diff checks pass. No source ownership switch is enabled.

Aggregate clone-policy integration: constructors derive cloning permission from
actual array elements, struct fields and the active union payload. Known copyable
callables can be cloned inside supported arrays/records/unions, including nested
arrays and array-bearing field projections of a proven-safe parent. Owning closures
reject transitively with `UnclonableClosure`; unknown callable contents still reject
with unresolved ownership. Policies follow owned bindings, clone results and
selected branch/loop result merges without changing ordinary transfer rules.

Mutation/replacement cannot silently invalidate an earlier cloning guarantee:
writes introducing forbidden/unknown contents into a proven-safe root reject.
Forbidden or unresolved roots conservatively retain their restriction after writes;
this is not general path-sensitive or per-field clone-policy refinement. Dynamic
callable fields, unknown parameters/call results and other opaque callable flows
still need integration before the source ownership switch.

Three new tests cover safe/owning/unknown nested contents, empty arrays, record and
union construction, field/element writes, selected results, verified publication
and exhaustive allocation failures. All 27 producer tests and 10 CFG move tests
pass in Debug/ReleaseSafe. All 135 IR tests and 45 borrow tests pass in ReleaseSafe;
producer discovery passes 28/28 including its root, and executable/formatting/diff
checks pass. No legacy source behavior or borrowing check was changed.

Callable struct-field integration: known record construction now derives dynamic
copy/move facts from its actual fields and carries compatible callable/clone facts
through nested field places, whole-value copies/moves, explicit clones and local
storage. Callable fields can be read, invoked, transferred and compatibly replaced;
one-shot fields preserve sibling availability and cannot be revived by reading a
consumed field or self-assigning a partially moved parent. Unknown fields and
copy/owning policy changes still reject. Replacement validates known nested facts,
including safe callback-array fields inside an otherwise unclonable parent.

`Ir.needsOwnershipStorage` now exposes arrays/functions through inline struct/union
layouts without traversing referents or function signatures. Body lowering uses it
for ordinary locals/parameters, so callable-only aggregate aliases have visible
transfer boundaries. `needsArrayCopy` retains its existing backend behavior.
Generic template carriers are unchanged. Callable fields beneath array/union
projections, opaque parameters/returns, general whole-record merges and captured
callable aggregates remain conservative; no source ownership switch is enabled.

Four new field producer tests cover real-source copy/clone/call/move/replacement,
nesting, stale policies, verified publication and exhaustive allocation failures.
All 31 producer tests and 10 CFG move tests pass in Debug/ReleaseSafe. All 136 IR,
45 borrow and 4 callable-flow tests pass in ReleaseSafe; focused storage tests pass
in both modes. A new generated-C regression for nested field copies, replacement
and cloning passes O0/O3 with forced GC, in both Debug/ReleaseSafe test runners.
The executable build passes. Broader inferred-closure testing still has the two
existing readonly-array-write fixtures (`out`/`values`, `immutable_assignment`);
they also fail with the prior storage predicates and were left unchanged.

Owner/borrow integration, first step: the producer now emits readonly slice/view
loans and `MoveCheck.checkWithViewLoans` combines them with availability. Reusing
`ViewFlow` provenance/liveness rejects owner moves, overlapping replacement and
mutation while a view is live, while allowing reads, explicit clones, last-use
expiry, sibling-field moves and rebinding that releases an earlier target. View
aliases, subviews, retained descriptors, branches and loop lifetimes are tracked.
Selected-edge accesses use conservative instruction-entry liveness for now.

IR move assertions now own a third table of view loans atomically. Every local
owned-source view root must be covered; invalid/duplicate/missing roots and invalid
owner IDs/types reject. Verification recomputes current lifetimes, and existing
shared-array/reference/effect checks still run. These remain lowering assertions,
not certificates of event/owner correspondence. Incoming/captured views, borrowed
view returns and unsupported borrowing operations remain withheld from this local
producer until their lifetime contracts are integrated.

Three new view tests cover real-source live/dead loans, aliases, subslices, explicit
clones, owner capture transfers, field overlap, rebinding, branches and loops, plus
qualified conflicts, publication/replacement/reverification and exhaustive
allocation failures. All 34 producer tests and 10 CFG move tests pass in Debug and
ReleaseSafe. All 3 IR assertion tests pass in Debug; all 136 IR tests and 45 borrow
tests pass in ReleaseSafe, and the executable build passes. No source switch or
removal of existing borrowing checks has occurred. Shared-reference owner moves,
reference writes/reborrows, traversals and borrowed-capture integration remain.

Owner/borrow integration, reference step: local reference reservations now carry
owner loans. Shared reference reaching definitions and last-use liveness are reused
by ownership checking, including reference rebinding, loaded argument snapshots,
branches and loops. Live references prevent overlapping owner moves, replacement
and mutation; copyable reads/writes remain supported. Mutable borrow activation
contributes exclusive capture inference without conflicting with its own loan.
Existing reference permissions, alias and call-effect checks remain intact.

IR assertions optionally own a fourth table of reference loans, copied atomically
with the other tables. An explicit table requires coverage of local reservations;
missing, malformed and duplicate entries reject. Verification recomputes liveness.
A null table retains legacy reference checking without claiming owner coverage.
At this checkpoint incoming references and non-copyable dereferences remained
unsupported by the staged producer; the following step adds restricted incoming
reference support. Derived borrowed-value lifetimes, local reference writes of
owned values, reborrows and borrowed capture environments still need integration.

Three new reference producer tests cover owner freezing/expiry, argument snapshots,
rebinding, branches/loops, qualified conflicts, assertion publication/reverification
and exhaustive allocation failures. All 37 producer tests and 10 CFG move tests
pass in Debug/ReleaseSafe; build discovery passes 38/38 including its root. All 46
borrow tests pass in Debug/ReleaseSafe, all 3 IR assertion tests pass in Debug and
all 136 IR tests pass in ReleaseSafe. Executable, formatting and diff checks pass.

Approved and implemented, restricted temporary move-out: whole-pointee moves
through incoming `&mut T` parameters are accepted in straight-line bodies when
every target is restored before observation, calls, forwarding or exit. Extracted
values have independent ownership places; restoring the target never revives a
transferred extracted value. Multiple distinct mutable formals support the pure-Nov
`std.mem.swap` pattern as well as `replace`. Distinctness relies on the existing
caller borrow proof, which rejects overlapping mutable reference arguments.

This is deliberately not general temporary move-out: bodies containing CFG regions,
captured/global storage or reference forwarding reject. While any hole is open,
only inert local transport, permitted distinct mutable-formal reads and exact-target
restoration are accepted. Shared references cannot move out. At this checkpoint,
local non-copyable dereferences and callable-dependent pointees remained unsupported.
No unsafe API,
new primitive, `@move` builtin or source-semantics switch was introduced.

Three new temporary-reference-move tests cover source-shaped replace/swap,
simultaneous holes, missing/wrong restoration, rereads, calls/observations/exits,
shared reads, duplicate local/forwarded mutable arguments, moved-value reuse,
assertion publication/reverification and exhaustive allocation failures. The full
MoveCheck-filtered unit suite passes in Debug/ReleaseSafe, as do the focused caller
reference-loan and forwarding-permission regressions. Executable build, formatting
and diff checks pass.

Local temporary move-out integration: stable mutable references to whole local
slots now support the same straight-line move/restore pattern. Moving consumes the
actual owner place and invalidates retained snapshots; the extracted value gets
independent ownership. Only the matching reference loan is exempted for its own
move and exact-target restoration. Other live references/views still conflict.
Owner reads/writes while its target is uninitialized reject, and restoration does
not revive a separately transferred extracted value.

Rebinding, projected/indexed targets, captured/global storage, reference forwarding,
CFG bodies and callable-dependent pointees remain conservatively unsupported.
Replacement values must be evaluated before opening the hole unless their evaluation
uses only the permitted inert transport. This does not add general derived-value
borrow lifetimes or enable source-level ownership enforcement.

Two new tests cover lowered source and IR, repeated local move/restore, restored
owner observation, missing/wrong restoration, rereads, calls/early exits, shared
moves, competing references/views, extracted-value reuse, assertion publication and
reverification, plus exhaustive allocation failures. All 54 MoveCheck-filtered tests
pass in Debug/ReleaseSafe. All 46 borrow tests and 136 IR tests pass in ReleaseSafe;
executable build, formatting and diff checks pass.

Non-consuming borrowed clones: direct `@clone(p.*)` now preserves the original
owner and creates an independent cloned owner through shared/mutable incoming
formals and stable shared/mutable references to whole local slots. The borrowed
read aliases its owner only for the immediately following clone instruction; an
exhaustive operand-use check rejects duplicate, mixed, escaping or delayed uses.
Adjacency prevents owner replacement, calls or loan-expiry effects between read
and clone. This is not general derived borrowed-value lifetime tracking.

Nested callable clone policies remain enforced: owned captures reject transitively,
and unresolved callable-containing pointees remain conservative. CFG bodies,
local reference rebinding, indexed and snapshot-backed references remain
unsupported for this path; the following step adds canonical struct field paths. Existing temporary move-out and loan checks are retained;
no source ownership switch is enabled.

Two new tests cover lowered source and IR, shared/mutable local/incoming references,
original-owner availability, clone independence, callable policies, malformed uses,
intervening move/write/call gaps, publication/reverification and exhaustive
allocation failures including atomic republication. MoveCheck, BorrowCheck and IR
filtered unit suites pass in Debug/ReleaseSafe. Executable build, formatting and
diff checks pass.

Borrowed struct-field clones: stable local references may now select canonical
struct field paths, including nested owned arrays/aggregates. Adjacent single-use
clones read the selected field place and preserve its callable clone policy, rather
than reading or transferring the entire parent. Moving the selected field, its
ancestor or whole owner before the clone still rejects; disjoint sibling moves are
accepted while the field reference remains live.

Reference loan metadata continues to name the reservation root. Owner-transfer
checking narrows the conflict footprint only when every activation resolves to
known disjoint canonical fields. Missing projections, unknown/indexed/snapshot or
whole-target activations retain conservative root overlap. Temporary move-out
remains whole-target-only; no new source semantics or lifetime rules are enabled.

Two new clone tests cover lowered source and IR, nested fields, sibling transfers,
selected/ancestor moves, clone independence, callable policies, assertion
publication/reverification and exhaustive allocation failures. A borrow-checker
regression covers conservative footprint fallbacks. MoveCheck and BorrowCheck
filtered suites pass in Debug/ReleaseSafe; all 47 borrow tests and 136 IR tests pass
in ReleaseSafe. Executable build, formatting and diff checks pass.

Borrowed array-element clones: adjacent, single-use `@clone(p.*)` now accepts
references to owned elements of stable whole local arrays, including nested array
and aggregate elements. The borrowed descriptor retains the array parent's owner
identity until cloning; its clone gets independent ownership. The parent's recursive
clone policy must prove safety; owning callable captures reject and unresolved
callable contents remain conservative. Indexed loans retain array-wide protection.

A conservative stability whitelist rejects mutation, replacement, calls and printing
between snapshot/reservation and clone. Printing is not inert: generated formatting
can call user-defined converters. Structural verification already requires indexed
snapshots to load the exact reserved slot immediately before reservation; new
regressions reject wrong-owner, aliased, cloned, earlier and projected snapshots.
Indexed field projections, iteration references, rebinding, CFG bodies and selected
callable-dependent transfers remain unsupported. Temporary move-out stays
whole-target-only, and no source ownership switch is enabled.

New source/IR tests cover owner availability, clone independence, mutation/move
conflicts, snapshot provenance, formatter effects, callable policies, descriptor
single-use/adjacency, assertion publication/reverification and exhaustive allocation
failures. MoveCheck and snapshot-provenance filtered suites pass in Debug/ReleaseSafe;
all 47 borrow tests and 136 IR tests pass in ReleaseSafe. Executable build, formatting
and diff checks pass.

Borrowed clones in control flow: adjacent, single-use clones through stable whole
local/incoming references and canonical struct fields now work inside branches and
loops. Existing CFG availability and reference liveness detect path-dependent moves,
backedge reuse, partial-parent moves and overlapping mutation. Borrowed descriptors
must also be execution-adjacent to their clone: the read has one fallthrough edge
to the clone, and no other predecessor may enter it. Clones remain independent
owners, and conditional writes cannot upgrade forbidden/unknown callable policies.

Actual temporary move-out remains straight-line-only. At this checkpoint indexed
borrowed clones still rejected CFG bodies; the following step narrows that restriction.
Reference rebinding and general derived borrowed-value lifetimes remain unsupported;
no source ownership switch or retirement of existing checks occurs.

Six new tests cover lowered source and verified IR, branches/loops/zero-trip paths,
local/shared/mutable/incoming references, nested sibling independence, moved owners
and clones, borrow conflicts, callable policy conservatism, retained restrictions,
assertion publication/reverification and exhaustive allocation failures. All 69
MoveCheck-filtered tests pass in Debug/ReleaseSafe, and all 47 borrow tests and 136
IR tests pass in ReleaseSafe. Executable build, formatting and diff checks pass.

Indexed borrowed clones in control flow: snapshot/reservation capture and the
borrowed read may now appear inside branches and loops when their interval forms
a single-entry, straight-line basic block. Every entry refreshes capture; no edge
may skip it or enter later in the interval. The existing effect whitelist still
rejects mutation, replacement, calls and formatting between capture and clone.
Read-to-clone adjacency is checked separately. CFG construction is shared by the
producer and interval validation.

This supports fresh element references within loop iterations, zero-trip loops,
branch-local clones and mutation after the reference's last use. Cross-region and
backedge reuse of earlier descriptors remains unsupported, even if a particular
program might be safe. Array-wide loan coverage, callable restrictions and
whole-target-only straight-line temporary move-out remain unchanged. No source
ownership switch is enabled.

Two new tests cover lowered source and verified IR, fresh branch/loop captures,
owner/clone availability, zero-trip and per-iteration initialization, mutation after
last use, stale-region rejection, publication/reverification and exhaustive
allocation failures. All 71 MoveCheck-filtered tests pass in Debug/ReleaseSafe;
all 47 borrow tests and 136 IR tests pass in ReleaseSafe. Executable build,
formatting and diff checks pass.

Borrowed clones after reference rebinding: straight-line local reference loads now
resolve the most recent preceding slot binding, rather than the slot's original
or final target. Earlier loaded SSA capabilities retain their original target.
Whole-value and canonical-field clones use the resolved owner's availability and
callable clone policy; rebinding cannot grant earlier owning captures clone access.

Rebinding in CFG bodies remains conservative, as do temporary move-outs in any
body with rebinding. Indexed clones still require their effect-free capture interval;
this step does not relax that whitelist. Raw reference slots cannot be dereferenced,
and rebinding from loaded reference aliases remains structurally unsupported.
No general alias semantics or source ownership switch is introduced.

Two new tests cover lowered source and verified IR, repeated/shared/mutable/field
rebinding, independent clones, released old targets, retained loaded snapshots,
selected-owner moves, callable policies, publication/reverification and exhaustive
allocation failures. All 73 MoveCheck-filtered tests pass in Debug/ReleaseSafe;
all 47 borrow tests and 136 IR tests pass in ReleaseSafe. Executable build,
formatting and diff checks pass.

Definite-target reference rebinding in CFG: borrowed clones now reuse the borrow
checker's reaching-origin analysis to resolve a loaded local reference when every
reachable predecessor agrees on one reservation with one activation. Branch-local
rebinds, definite overwrites after merges and per-iteration rebinds can therefore
clone whole values/struct fields without guessing the selected owner. Loaded SSA
snapshots retain their earlier target. Ambiguous owners or activations reject;
this is not general path-dependent multi-owner clone flow.

`BorrowCheck.uniqueReferenceStarts` returns an owned instruction-indexed table,
sharing the existing `ReferenceFlow` proof rather than maintaining a second CFG
solver. The producer allocates it only for functions containing rebinding. Temporary
move-out and indexed capture-effect restrictions remain unchanged; no source
ownership switch is enabled.

A new source test covers definite branch/loop/field targets, released owners,
backedge moves, ambiguous loop targets and callable policies. A borrow-checker test
covers branch/loop joins, retained snapshots, definite overwrites, ambiguous
activations and exhaustive allocation failures. Existing publication/OOM tests
exercise the integrated table. All 74 MoveCheck-filtered tests pass in
Debug/ReleaseSafe; all 48 borrow tests and 136 IR tests pass in ReleaseSafe.
Executable build, formatting and diff checks pass.

Borrowed clones of indexed record fields: direct adjacent clones now support
`&items[index].field`, including nested struct field paths and captures refreshed
inside a branch/loop basic block. The descriptor retains the whole array's owner
identity, not a fictitious canonical element place. Array-wide loan protection,
snapshot stability, single-use and whole-target-only temporary move rules remain.

Clone checks inspect the selected layout: a field containing no callable values is
not blocked by an unrelated owning-closure sibling. Fields that themselves contain
callables still require the parent's conservative recursive clone guarantee; owning
or unresolved callable contents reject. No source ownership switch is enabled.

Two new source/IR tests cover nested paths, shared/mutable references, CFG refresh,
owner/clone moves, callable siblings, rejected extraction, assertion publication,
reverification and exhaustive allocation failures. All 76 MoveCheck-filtered tests
pass in Debug/ReleaseSafe; all 48 borrow tests and 136 IR tests pass in ReleaseSafe.
Executable build, formatting and diff checks pass.

Traversal owner freezing: local `array_loan` capabilities now share the owned
reference-loan table and liveness proof. The producer covers traversal activation,
`loan_use`, iteration lengths and zipped length checks. Live traversal capabilities
block owner replacement and moves even when the owner is subsequently restored;
matching mutable iteration activations remain authorized through their own loan.
Explicit loan metadata must cover every local traversal as well as reservations.

Two source/IR tests cover ordinary iteration, scalar reference traversal, last-use
expiry, replacement/restored moves, publication, missing metadata and exhaustive
allocation failures. All 78 MoveCheck-filtered tests and all 48 borrow tests pass
in Debug/ReleaseSafe; all 136 IR tests pass in ReleaseSafe. Executable build,
formatting and diff checks pass.

Remaining lowering gap: reference iteration currently materializes its source in
a hidden ordinary local slot. The staged producer treats that as an owning move,
so reusing the original after reference iteration still fails staged analysis.
The next step must distinguish compiler-generated borrowed traversal snapshots
from source-level owning bindings. No source ownership switch is enabled.

Borrowed traversal snapshot lowering: compiler-generated reference-iteration
snapshots now carry explicit `Instruction.traversal_snapshot` metadata. They remain
runtime array slots, but the staged producer maps them to the original owner without
consuming it. Snapshot loads preserve version checks, and projected/non-owning
tracking rejects attempts to transfer a hidden descriptor as an owning value.
Single and zipped reference iteration now permit using/moving the original owners
after their loans end, including mutable scalar element traversal.

Structural verification restricts the marker to unboxed array local slots initialized
from a local load and rejects rebinding those slots. Existing legacy runtime and
borrow behavior remain unchanged; this metadata does not enable source moves.

Source checks cover readonly/mutable/zipped iteration and original-owner reuse.
Extended traversal OOM tests cover borrowed place identity and rejected ownership
escape. A new IR allocation-failure test covers valid publication and malformed
marker placement, owning initializers, boxing, scalar layout and snapshot writes.
All 78 MoveCheck-filtered tests pass in Debug/ReleaseSafe; all 137 IR and 48 borrow
tests pass in ReleaseSafe, and traversal-lowering tests pass in both modes.
Executable build, formatting and diff checks pass.

Borrowed iteration-element clones: adjacent, single-use `@clone(row.*)` now accepts
references carrying validated traversal provenance. The exact traversal slot and
live capability protect the descriptor, rather than requiring snapshot refresh in
a single basic block. Shared/mutable and zipped traversal clones preserve the
original owners; clone results have independent storage. Callable clone restrictions
remain, and moving an owned element out through an iteration reference still rejects.

Two source/IR tests cover arrays/records, readonly/mutable/zipped/empty traversals,
original-owner reuse, cloned-value moves, owning callable rejection, publication,
reverification and exhaustive allocation failures. All 80 MoveCheck-filtered tests
pass in Debug/ReleaseSafe; all 48 borrow tests and 137 IR tests pass in ReleaseSafe.
Executable build, formatting and diff checks pass. No source ownership switch is
enabled.

Approved higher-order contract direction: infer callable requirements from bodies
without adding function-type modifiers. Preserve requirements as checked metadata
when functions are passed/stored; explicit constraints, if needed later, belong in
the planned trait system. Reusability is distinct from copyability and cloning.
Unknown callback flow must never be assumed reusable or copyable.

`src/CallbackRequirements.zig` now snapshots per-parameter invocation counts
(never/at-most-once/repeatable), cloning requirements and unresolved flow. CFG path
maxima distinguish mutually exclusive calls from sequential or loop-carried calls.
Requirements propagate to a fixed point through known callable targets, including
stored helper functions and recursion, using existing `CallableFlow` analysis.
Callback escapes, unsupported aliases, indirect higher-order arguments and reuse
after owning forwarding remain unresolved rather than receiving false permission.
Rebuild snapshots after IR mutation; contracts are not source enforcement yet.

Three owning tests cover source cases, clone/escape behavior, path counts, helper
propagation, recursive convergence, stale snapshots and exhaustive allocation
failures. They pass in Debug/ReleaseSafe, and build discovery passes 4/4 including
its root. Executable build, formatting and diff checks pass. The next step connects
inferred requirements to staged callback argument validation.

Staged callback argument checking: known functions and closures retain a target
whose inferred callback requirements follow local aliases, canonical struct fields
and compatible merges/rebinding. A one-shot owning callback may be passed to a
once-calling helper, but repeating helpers reject it with `IncompatibleCallback`;
cloning helpers reject unclonable environments. Ordinary callback arguments still
transfer ownership according to their actual capture policy. Reusability is never
used as copy permission.

Mixed helper requirements reject conservative merges rather than selecting a weaker
contract. Unresolved requirements, callback parameters inside the producer, callable
returns, borrowed environments and general higher-order flow remain unsupported.
Contracts are checked when the producer runs; existing published move assertions
do not yet request persistent callback-contract reverification. Source semantics
remain staged.

Three source/IR tests cover one-shot/reusable callbacks, cloning, argument moves,
stored helper functions, struct fields, compatible/incompatible merges and writes,
snapshot rebuilding and exhaustive allocation failures. All 83 MoveCheck-filtered
tests pass in Debug/ReleaseSafe, all 3 callback-inference tests pass in both modes,
and all 48 borrow tests and 137 IR tests pass in ReleaseSafe. Executable build,
formatting and diff checks pass.

Persistent staged callback checking: `MoveAssertions.callback_contracts` now opts a
function into rebuilding producer coverage and inferred callback requirements on
publication and every IR verification. Reverification detects changed callee bodies
or targets, rather than trusting an earlier contract snapshot. Incompatible callable
capabilities map to `InvalidCall`; unsupported producer coverage still rejects.
The flag is copied atomically with the assertion tables and defaults off for legacy
assertions. Existing structural and borrow/effect checks remain active.

Extended callback OOM tests cover the retained flag, helper mutation from one call
to repeated calls, verification failure and atomic rejection of replacement assertions.
All 83 MoveCheck-filtered tests pass in Debug/ReleaseSafe, all 3 inference tests pass
in ReleaseSafe, and all 137 IR and 48 borrow tests pass in ReleaseSafe. A combined
validation command timed out during the final borrow-test compilation; the remaining
checks subsequently passed separately. Executable build, formatting and diff checks
pass. Callback parameter bodies and general higher-order flow are still staged gaps.

Callback formal-body checking: supported callback parameters now receive abstract
owning callable facts from their inferred requirements. They are conservatively
non-copyable even when reusable; repeatability permits invocation only. A single-call
formal is consumed on invocation, repeated-call formals remain callable, and explicit
cloning is allowed only when inferred as a requirement. Known-helper forwarding is
checked against these facts. Unsupported escapes/aliases and nested higher-order
contracts remain unresolved rather than receiving fabricated targets.

A new source test covers once/repeated/branch/loop invocation, cloning and forwarding.
The callback OOM fixture now publishes and reverifies both helper and caller proofs,
checks move classification of the abstract formal and retains caller rejection after
helper mutation. All 84 MoveCheck-filtered tests pass in Debug/ReleaseSafe, all 3
inference tests pass in ReleaseSafe, and all 137 IR and 48 borrow tests pass in
ReleaseSafe. Executable build, formatting and diff checks pass. No source ownership
switch is enabled.

Approved provisionally, escaping readonly owned captures: a returned closure such
as `let make: (items: []int) -> () -> uint = () { @len(items) }` now promotes its
owned capture into a move in the staged producer. Owning the environment does not
make it one-shot: readonly invocation remains reusable, but assignment transfers
ownership and cloning rejects. Both this inference and callback capabilities must
be revisited with the eventual trait and explicit-capture design.

A conservative backward escape analysis follows returned values through local
transport/replacement, branches/loop yields, array/record/union construction and
supported projections. It promotes only supported readonly owned captures without
borrowed components or shared mutable capture cells. Nonescaping use-based capture
inference is unchanged; borrowed inputs are not cloned or converted into owners.
Interprocedural returned-closure flow, callback-valued captures, escaping borrowed
lifetimes and mutable capture-cell migration remain unsupported. No source ownership
switch is enabled.

Two source/IR tests cover direct/aliased/explicit/conditional/loop/aggregate returns,
repeated calls before return, moved original owners, unclonable owning environments,
borrowed/mutable rejection, publication/reverification, atomic replacement and
exhaustive allocation failures. All 86 MoveCheck-filtered tests pass in
Debug/ReleaseSafe, all 3 inference tests pass in ReleaseSafe, and all 137 IR and
48 borrow tests pass in ReleaseSafe. Executable build, formatting and diff checks pass.

Returned-callable ownership now flows through supported known factory calls. The
producer checks the factory body, combines compatible explicit/implicit returns,
and carries the returned target's transfer, one-shot and cloning facts into the
caller. Forwarding factories work; owning reusable results remain non-copyable and
unclonable, while copied environments retain their copy/clone permissions. Caller
arguments still transfer normally. Distinct factory targets cannot be merged under
a representative with potentially different returned-environment policies.

Inference rejects recursive factory cycles and uses a bounded return path rather
than recursing indefinitely. Unknown callbacks, callback-valued captures, borrowed
returned environments and factory results inside capture summaries remain
unsupported. Returned-callable callers opt into persistent producer reverification;
changing a returned closure from reusable to one-shot invalidates a caller that
invokes it twice. Source ownership semantics remain staged.

Two new source tests cover owning/reusable/one-shot/copied results, forwarding,
argument/result moves, unclonable environments, mixed factories and recursion.
Expanded IR/OOM tests cover factory callers, independent environments, persistent
reverification and atomic rejection after returned-policy mutation. All 88
MoveCheck-filtered tests pass in Debug/ReleaseSafe; all 3 inference tests, 137 IR
tests and 48 borrow tests pass in ReleaseSafe. Executable build, formatting and
diff checks pass.

Direct callback-valued captures now carry concrete callable facts into capture-body
analysis. Copied callbacks preserve copy/clone permission; consuming callbacks make
wrappers owning and one-shot. Escaping readonly captures of owning reusable callbacks
move into the outer environment without making it one-shot. Backward escape flow
also follows closure captures, so nested escaping environments promote their owned
inputs transitively. Owning closure cloning still rejects at every nesting level.

Unknown callable captures, callable-bearing aggregate captures, mutable callback
cells, nonescaping borrowed environments and captured factory-return inference
remain conservative. Callback-parameter escapes and general higher-order factories
are not enabled by concrete local capture facts. No source ownership switch occurs.

Three source/IR tests cover copied/owning/transitive environments, reused moved
callbacks, cloning rejection, mutable cells, factory results, publication,
reverification, atomic replacement and exhaustive allocation failures. All 91
MoveCheck-filtered tests pass in Debug/ReleaseSafe; all 3 inference tests, 137 IR
tests and 48 borrow tests pass in ReleaseSafe. Executable build, formatting and
diff checks pass.

Approved interim lifetime boundary: escaping closures must own their captures
until explicit lifetime/trait contracts are designed. Retaining a borrowed view or
reference in a returned closure remains unsupported; no inferred returned-closure
lifetime dependency is introduced. Explicit `@clone` before capture may detach an
owned snapshot, but the compiler must never insert that copy silently. Local
nonescaping borrowed environments remain independent implementation work.

A frontend regression covers borrowed views, array/scalar references, local slices
and transitive returned environments, checking `unsupported_borrow` and related
owner spans. An explicit-clone positive case confirms owned detachment still works.
The focused test passes in Debug/ReleaseSafe. Existing frontend rejection already
enforced this boundary; no runtime behavior was changed.

Local readonly borrowed closures: supported nonescaping closures may now borrow
immutable local owned arrays/aggregates or owning reusable callbacks. Copies,
explicit clones and transitive local wrappers retain the original loans until the
last use of every derived callable. `ClosureFlow` uses strong slot updates, loaded
SSA snapshots and edge-aware branch/loop transport; owner moves, replacement and
mutation remain frozen while a shared environment loan is live.

Move assertions own a fifth closure-loan table atomically. Persistent producer
reverification recomputes lifetime protection after body mutation. Metadata remains
staged lowering assertions, not a certificate of event/owner correspondence.
Borrowed callable storage in arrays/records/unions, mutable capture cells, exclusive
environments and escaping borrowed inputs remain unsupported. Aggregate insertion
rejects instead of silently losing loan provenance. Nonescaping borrowed environments
remain copyable/clonable only because their readonly loans follow every copy; owning
closures remain unclonable. No source ownership switch is enabled.

Four source/IR tests cover last use, clones, callback arguments, conditional/loop
lifetimes, transitive captures, owning callback borrows, rebinding, loaded argument
snapshots, rejected aggregate storage, atomic metadata, reverification and exhaustive
allocation failures. An owning `ClosureFlow` test covers retained snapshots/clones
under OOM and is discovered by the build runner (2/2 including root). All 95
MoveCheck-filtered tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests
pass in ReleaseSafe, and closure-flow tests pass in both modes. Executable build,
formatting and diff checks pass.

Approved provisionally: invoking a reusable closure that mutates captures does not
require `let mut` on the closure binding. Its inferred environment supplies exclusive
permission, like an immutable binding to `&mut T`. Exclusive environments must remain
non-copyable/unclonable and prevent competing access while live. Revisit this rule
with the trait/explicit-capture redesign; no new callable modifier syntax is approved.

Copy-snapshot prerequisite: copyable local loads now read their owner at evaluation
and produce independent logical snapshot places, including copied record/callable
facts. Later consumers no longer masquerade as reads of the original storage.
This preserves saved values across replacement and will distinguish saved-before-
borrow reads from reads performed during an exclusive environment loan. Owned
non-copyable loads retain their existing place/version-token behavior.

A source/IR/OOM test covers snapshot independence, evaluation-time read placement,
copied records, publication and reverification. All 96 MoveCheck-filtered tests pass
in Debug/ReleaseSafe. Executable build, formatting and diff checks pass. Exclusive
closure loans are the next implementation step; no source ownership switch is enabled.

Local exclusive closure loans now implement the provisional invocation rule:
`let increment = () { count += 1 }` may be called repeatedly without making the
closure binding mutable. The environment borrows the mutable capture exclusively;
the closure remains non-copyable and unclonable. Calls carry exclusive receiver
effects, so nested wrappers infer the same permission instead of borrowing a
mutating callback readonly. Moving the closure transfers its loan normally.

Closure-loan metadata preserves a per-owner mutable bit. Exclusive loans freeze
reads/copies as well as writes/moves, including evaluation-time snapshots and
non-copyable descriptor loads. Shared loans retain their previous readonly behavior.
Saved copyable values from before loan creation remain independent, and original
owners become accessible after the last invocation. Supported callback helpers may
own and repeatedly invoke an exclusive environment without assuming copy permission.

Three source/IR tests cover immutable callable bindings, repeated calls, argument
order, saved snapshots, owner reads/writes, competing acquisitions, last-use release,
moves/cloning, nested callbacks, helper contracts, array mutation, escaping rejection,
metadata persistence, reverification and exhaustive allocation failures. All 99
MoveCheck-filtered tests pass in Debug/ReleaseSafe; all 137 IR and 48 borrow tests,
3 inference tests and the closure-flow test pass in ReleaseSafe. Executable build,
formatting and diff checks pass.

This remains staged ownership checking, not source activation. Escaping mutable
capture cells, mutable callback cells, readonly captures of shared mutable cells,
borrowed callable aggregate storage and general escaping-borrow lifetimes remain
unsupported. Revisit immutable-binding invocation and inferred capabilities with
the trait/explicit-capture redesign; no callable modifier syntax was added.

Readonly captures of mutable local cells now use shared closure loans. Such
closures and their explicit clones may coexist with ordinary reads and other shared
readers. Replacement/mutation and exclusive capture acquisition remain blocked until
every derived reader's last use; exclusive access can then be acquired normally.
Capturing a mutable binding does not itself make invocation exclusive when the body
only reads it. Escaping mutable cells still reject with `EscapingBorrowedCapture`.

Two source/IR tests cover shared readers, clones, shared/exclusive conflicts in both
creation orders, last-use release, array-handle rebinding, escaping rejection,
readonly metadata persistence, reverification and exhaustive allocation failures.
All 101 MoveCheck-filtered tests pass in Debug/ReleaseSafe; all 137 IR and 48 borrow
tests, 3 inference tests and the closure-flow test pass in ReleaseSafe. Executable
build, formatting and diff checks pass. Source ownership semantics remain staged.

Approved deferral: escaping mutable capture cells remain unsupported until explicit
capture control is designed. Do not infer either a private copy of copyable contents
(like Rust move captures) or ownership transfer of the binding's storage cell.
Those alternatives change observable pre-return behavior and remain undecided.
Local shared/exclusive cell captures continue to work under their existing loans;
readonly owned captures may still move into escaping closures as previously approved.

A regression checks the returned-counter example, explicit returns, aggregate escape
and cloning a reader before return. Each rejects with `EscapingBorrowedCapture` in
the staged producer rather than silently detaching or transferring a mutable cell.
This does not activate the replacement source ownership model.

Borrowed callable reference-carrier guard: taking a reference to a locally borrowed
closure now rejects in the staged producer. Current closure provenance tracks value
carriers, not reference arguments; accepting `inspect(&get, later_effect())` could
otherwise end a capture loan before the referenced callback is invoked. Owned
callable references remain subject to existing owner/reference checks. A source
regression covers delayed argument effects and plain reference creation and passes
in Debug/ReleaseSafe. No source ownership activation or runtime change is introduced.

Borrowed callable struct storage: direct/nested inline structs now retain closure
loan provenance through construction, whole-value copies/clones/moves, whole-slot
replacement and field reads. Shared callback environments remain copyable under
tracked loans; exclusive callback fields make their containers non-copyable and
unclonable. Loaded struct snapshots retain their earlier loan roots after rebinding.
`ClosureFlow` conservatively carries all inline field origins rather than claiming
field-sensitive loan liveness.

Guarding unsupported carriers remains essential: borrowed callable records cannot
yet be passed to functions, borrowed by reference, inserted into arrays/unions,
introduced by member writes or passed through custom formatting hooks. Recursive
field-fact checks reject these paths instead of losing nested provenance. Record
captures with callable contents remain unresolved. Scalar projections no longer
promote unrelated callback fields as escaping; real callable-bearing results still
receive the existing escape analysis. Source ownership semantics remain staged.

Four source/IR tests cover nested records, shared copies/clones, exclusive field
invocation, owner/result moves, whole-slot rebinding, retained snapshots, scalar
projection, rejected carriers/hooks, publication/reverification, atomic replacement
and exhaustive allocation failures. All 107 MoveCheck-filtered tests pass in
Debug/ReleaseSafe; all 137 IR and 48 borrow tests, 3 inference tests and the
closure-flow test pass in ReleaseSafe. Executable build, formatting and diff checks pass.

Approved capture granularity: direct struct-field accesses capture disjoint field
paths (like Rust 2021). Whole-binding uses retain conservative whole-binding capture;
ancestor accesses subsume descendants. Staged capture inference and closure creation
now apply copied/shared/exclusive/owned effects to those selected places, including
nested paths and readonly escape promotion. A closure reading `pair.left` no longer
prevents moving `pair.right`; consuming `pair.left` makes the closure one-shot without
moving the unused sibling. Mutable-cell escape remains unsupported as deferred above.

Single-use projection loads charge the selected field, preserving independent copy
snapshots and conservative whole-value fallback when a load is reused. Field-owner
closure loans validate their canonical typed ancestry; publication/reverification
rebuild capture effects after body changes. Five source/IR tests cover sibling moves
before/after capture, nested paths, whole/ancestor fallback, copied fields, disjoint
mutable access, last-use release, escape promotion, one-shot calls, cloning rejection,
malformed projection metadata, atomic publication and exhaustive allocation failures.

This is logical capture precision, not a physical field-only environment layout.
IR/C closure environments still carry the existing whole binding/cell; unused handles
may therefore remain GC roots. Layout/root-retention optimization is deferred. Captures
of records containing callable fields remain unresolved; unsupported borrowed callable
carriers are not relaxed. All 112 MoveCheck tests pass in Debug/ReleaseSafe, all
137 IR and 48 borrow tests pass in ReleaseSafe, and the 3 callback-inference tests,
closure-flow test, executable build, formatting and diff checks pass.

Nested closure construction is now supported during staged capture analysis.
Shared/exclusive/consuming effects of an inner environment propagate to the outer
capture summary, retaining selected-field precision. Returned inner environments
move the required owned captures, preserve one-shot versus reusable callability,
and still reject escaping mutable cells. Analysis verifies each nested body and
bounds the combined environment/returned-callable inference path to 32 functions;
cycles reject as unresolved rather than recursing indefinitely. Calls returning
callables during capture summarization remain conservatively unsupported.

Five source/IR tests cover nested shared/mutable/consuming captures, sibling moves,
internal loan conflicts, returned environments, cloning rejection, metadata
reverification, recursion guards and exhaustive allocation failures. All 117
MoveCheck tests pass in Debug/ReleaseSafe; the 137 IR, 48 borrow, 3 callback-inference
and closure-flow tests pass in ReleaseSafe. Build, formatting and diff checks pass.

Approved global restriction is now represented in the staged proof: global slots
share a canonical place per global ID, initialized on entry, and consuming any
non-copyable global place or owned field reports `move_from_global` (`MoveFromGlobal`
at IR assertion publication/verification). Copyable loads remain independent
snapshots. Reads, formatting, indexing, readonly slices, explicit cloning and
replacement remain supported under existing loans; globals with unresolved callable
ownership still reject rather than assuming copy permission. This does not add
interprocedural global move-state tracking or activate new source ownership rules.

Four source/IR tests cover implicit/explicit returns, arguments, constructors,
branch/loop yields, array-bearing structs/unions and fields, copies/clones, readonly
views, global replacement/loan liveness, repeated-slot identity, malformed metadata,
publication/reverification and exhaustive allocation failures. Direct IR also covers
adjacent cloning through a global reference; source named references to globals
retain their frontend restriction. Current whole-program hidden-global effect checks
remain active and are not replaced by this local availability proof. All 121
MoveCheck tests pass in Debug/ReleaseSafe, and all 137 IR and 48 borrow tests pass
in ReleaseSafe. Executable build, formatting and diff checks pass.

`@clear` is now covered by the staged ownership producer as a mutation, not a
consumption or replacement. Local/global array owners, nested struct fields and
direct mutable reference parameters remain initialized after clearing. Availability,
view/reference loans and inferred exclusive closure captures guard the operation;
clearing one field does not consume a disjoint sibling. General local-reference
forwarding and indexed-owner transport still reject when provenance is unsupported.
Three source/IR tests cover moves/restoration, repeated clearing, global mutation,
partial structs, capture permissions, reference parameters, last-use release,
publication/reverification and exhaustive allocation failures. All 124 MoveCheck
tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests pass in ReleaseSafe,
and build/formatting/diff checks pass. A combined validation command timed out after
IR tests; the remaining borrow/build/check commands passed separately.

Built-in array `+` now consumes both operands in the staged producer at operand
evaluation and creates an independent result owner. It preserves recursive callable
clone restrictions and propagates escapes through both inputs; no hidden element
clone is introduced. Four source/IR tests cover moves/restoration, explicit cloning,
nested arrays, field moves, loans, evaluation order, global restrictions, closure
callability/escape, publication/reverification and exhaustive allocation failures.
The runtime allocation path is unchanged; consumed inputs permit later reuse.

Built-in array `+=` now mutates the selected target and consumes its RHS in the
staged producer. It preserves the target's initialization and version checks,
validates recursive callable clone-policy writes, and propagates escapes from
returned/global array storage into appended closures. Exclusive target captures
remain reusable with fresh RHS values; consuming a captured RHS makes the closure
one-shot. Five source/IR tests cover owner/source reuse, cloning, self-extension,
restoration, globals/fields, live loans, captures, escaping callable storage,
publication/reverification and exhaustive allocation failures.

Legacy readonly-to-writable capability adaptation can still insert implicit clones
before `+`/`+=` operands; source tests use matching capabilities, and direct IR covers
a readonly RHS consumed without copying. Those inserted clones retain their actual
IR meaning until the coordinated migration, rather than being mistaken for explicit
source moves. Local-reference/indexed descriptor transport remains conservatively
limited. Replacing the LHS while evaluating the RHS fails existing staged version
checks; this does not settle the deferred source evaluation-order proposal. Backend
allocation and capacity behavior remain unchanged; reuse of consumed storage is a
deferred optimization, not part of this ownership-proof change. All 133 MoveCheck
tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests pass in ReleaseSafe,
and the 3 callback-inference tests, closure-flow test, executable build, formatting
and diff checks pass. New focused concat/extend OOM groups each finish under a second
in Debug; no full frontend/backend or CLI-suite pass is claimed.

Approved ordinary-indexing rule: the staged producer distinguishes indexed
provenance from other conservative projections and rejects non-copyable indexed
transfers specifically with `MoveFromIndex`. Struct-field projections, nested
indexing and readonly conversions preserve that provenance; copying a scalar or
explicitly cloning an element creates an independent value. Union/traversal
projections retain their previous conservative restrictions instead of acquiring
indexed-move semantics accidentally. Source activation is still deferred with the
rest of the ownership migration.

Three source/IR tests cover binding/argument/return/constructor transfers, branch
and loop results, temporary arrays, negative indices, slices, selected struct
fields, concatenation/extension, closure bodies, borrowed reads, copyable elements,
explicit clones and owning-closure clone rejection. Assertion publication and
reverification preserve the specific error and prior metadata; exhaustive allocation
failures cover successful borrowed/cloned paths and failed indexed transfers.
All 136 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests
pass in ReleaseSafe, and executable build/formatting/diff checks pass. The new
focused source/IR/OOM group finishes under a second in Debug.

Consuming array iteration now has explicit staged metadata: `array_loan.consuming`
and immutable `iteration_binding` transport slots distinguish ownership transfer
from a borrowed indexed read. `src/OwnedIteration.zig` validates private source SSA,
zero-initialized monotone counters, unconditional driver progress, checked zip
cardinalities, guarded follower progress, and unique body/continuation selectors.
It rejects forged cursor escape, mutation or repeated selection rather than trusting
an annotation. Iteration-binding slots cannot be replaced or mutably borrowed.

The producer consumes each source at evaluation and uses an independent logical
cursor owner for internal length/control reads. Each body entry initializes one
logical element owner; continuation materialization aliases that same owner without
reviving it. Actual loads therefore reject use after a body move, while unused
continuation materialization does not create a spurious read. Partial struct moves,
whole-union transfers, early break results, fresh iterations and explicit clones
retain their ordinary ownership behavior. Published assertions always rebuild
consuming-iteration coverage, even when callback contracts were not requested.

The bounded proof supports single-array iteration and array-driven zips, including
open indices and user continuations after compiler cursor progression. At this
checkpoint, mixed zips with string/range drivers and unresolved callable-element
policies remained conservative; array-driver normalization below removes the former
source-level restriction.
String/range projection and UTF8 cursor reads are covered as copyable operations.
No runtime removal, per-element hole bitmap, storage reuse or source ownership switch
is introduced. GC may retain consumed handles in private cursor backing storage;
physical root/layout optimization remains deferred. Existing whole-program alias
checks remain active; the CLI iteration suite still passes its legacy runtime rules.

New validator tests cover forged cursor/slot/counter/guard/control metadata and OOM;
five producer source/IR tests cover scalar/nested/record/union elements, moves,
continuations, borrowed/cloned alternatives, zips, captures, global restrictions,
publication/reverification and exhaustive allocation failures. All 141 MoveCheck
tests and the 24-test consuming-iteration group pass in Debug/ReleaseSafe. All 137
IR, 48 borrow, 3 callback-inference and closure-flow tests pass in ReleaseSafe.
Frontend iteration/zip groups pass, the CLI iteration suite passes 5/5 with a 20s
per-test timeout, and build/formatting/diff checks pass. The new focused group,
including exhaustive allocation failures, finishes under a second in Debug.

Mixed-source zip lowering now prefers the first array as its private driver, even
when a string, range or borrowed view precedes it in the header. Source evaluation
remains left-to-right, and every bounded cardinality is checked before loans/body
execution. This gives consuming arrays the existing validated array-driven cursor
shape without trusting a new range/UTF8 progression annotation. Visible bindings,
continuations, early exits and Unicode scalar cardinalities are unchanged; inclusive
MAX ranges do not advance on exhaustion. Raw non-array-driven owned cursor IR still
rejects when it lacks a proof, rather than weakening the validator.

A staged producer test covers leading Unicode strings/ranges/views, nested owned
rows, continuation moves, empty arrays and narrow inclusive endpoints. The frontend
OOM matrix now includes driver replacement, and a Nov runtime regression covers
left-to-right header effects with strings/ranges before arrays and MAX endpoints.
All 142 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests
pass in ReleaseSafe, and the five frontend zip tests (including OOM) pass. All seven
CLI zip tests pass at O0/O3 with a 20s per-test timeout. Build, Zig/Nov formatting
and diff checks pass; no full frontend/backend or CLI-suite pass is claimed.

Concrete callable array elements now retain a uniform inferred environment policy
through literals, owner transfers, top-level capability conversions, explicit clones,
readonly views, inline record fields and concatenation. Copyable function elements
can be copied by indexing or borrowed-view iteration; consuming iteration transfers
non-copyable elements and enforces one-shot calls/cloning restrictions. A reusable
owning closure can also be invoked readonly through an index, but cannot move out
through indexing or be implicitly copied. Borrowed callable storage remains rejected.

Known element policies are invariant across writes, including callback-parameter
requirements; mismatched or unresolved writes reject rather than letting an earlier
loop or retained snapshot assume stale callability. Literal emptiness is not retained
as a storage invariant across moves/clones into slots/fields: a later loop backedge
may observe replacement. Empty or incompatible element facts never silently grant
copy/call permissions. Opaque reference forwarding and shared/exclusive captures of
tracked callable-array storage remain unsupported until policy-preserving argument
and capture flow is proven. Owning captures may still move storage away normally.

Indexed callable instructions force producer rebuilding on assertion publication
and verification even without the caller's optional callback-contract flag. Five
source/IR tests cover copyable/reusable/one-shot elements, views/clones, ordinary
indexing, record fields, constructors/writes/concatenation, callback contracts,
reference/capture boundaries, stale empty-state loops, publication/reverification
and exhaustive allocation failures. At this checkpoint, mixed-capability arrays,
opaque callable-array parameters/results, nested callable-element layouts and
generalized capability joins remained unresolved; the common-capability step below
extends the array case. No new callable syntax,
trait contract, implicit clone, runtime layout or source ownership switch is added.
All 147 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests
pass in ReleaseSafe, and the 3 callback-inference tests, closure-flow test, executable
build, formatting and diff checks pass. The new focused source/IR/OOM group finishes
in about one second in Debug; no full frontend/backend or CLI-suite pass is claimed.

Approved mixed callable-array inference is now implemented in the staged producer.
Element joins preserve the safe common environment capabilities: move/one-shot and
exclusive permission requirements combine conservatively, while clone permission
requires every element to permit it. The join is independent of literal/concatenation
order for supported concrete targets. Thus arrays may combine ordinary copyable
functions, reusable owning closures and one-shot closures without implicit copies
or guessed cloning permission. Common bounds apply to every selected element, not
an optimistic guess based on a constant index or one observed runtime element.

Writes may install a narrower-capability element while retaining the previously
established bound. They cannot retroactively make an earlier repeatable/copyable/
clonable promise invalid, nor upgrade a one-shot bound after replacement. Callback
parameter requirements must still be compatible, and distinct factories with
callable-dependent results remain unresolved: choosing an arbitrary representative
would not prove the returned environment's policy. General function-value CFG/slot
capability joins, opaque array carriers and nested callable layouts remain separate
work; the array-result flow step below extends only callable-element summaries. The previous
reference/capture and empty-storage guards remain unchanged.

Five source/algebra tests cover both literal orders, concatenation, consuming versus
borrowed iteration, repeated calls, explicit clone rejection, indexing, reusable
owning captures, safe writes, forbidden widening, callback arguments and factory
restrictions. This inference is explicitly revisitable with the trait/capture
redesign; no new syntax, implicit clone, runtime layout or source switch is introduced.
All 152 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests
pass in ReleaseSafe, and the 3 callback-inference tests, closure-flow test, executable
build, formatting and diff checks pass. Focused mixed-policy tests and the existing
callable-element publication/OOM group pass in Debug; no full frontend/backend or
CLI-suite pass is claimed.

Callable-element summaries now flow through conditional array/view results and
loop break/exhaustion results. Continuing paths use the approved common capability
bound; terminal arms do not inject unknown facts, nested-loop breaks belong only to
their own loop, and any genuinely unknown or incompatible yielding path keeps the
result unresolved. Existing edge-specific owner transfers and borrowed-view origin
tracking remain unchanged. This is not a general function-variable policy join.

Five source/IR tests cover copyable and mixed one-shot results, terminal/empty arms,
borrowed views and last use, loop exhaustion, nested loops, opaque/incompatible
inputs, mutation-driven reverification, atomic assertion replacement and exhaustive
allocation failures. No new syntax, implicit copy, runtime layout or source ownership
activation is introduced. All 157 MoveCheck tests pass in Debug/ReleaseSafe, all
137 IR and 48 borrow tests pass in ReleaseSafe, and the 3 callback-inference tests,
closure-flow test, executable build, formatting and diff checks pass. The focused
source/IR/OOM group finishes in about one second in Debug; no full frontend/backend
or CLI-suite pass is claimed.

Immutable direct callable-array captures now carry concrete element policies into
capture analysis. Readonly iteration/views and reusable indexed calls borrow their
source array; closure copies/clones retain that loan until last use. Consuming
iteration moves the entire captured array and makes the closure one-shot, even
when all elements are Copy. Array ownership is independent of element transfer.
Owning environments remain unclonable and one-shot elements cannot move through
borrowed indexing. Mutable captured cells, aggregate/nested capture facts and
opaque reference forwarding remain conservative. Returning callable factories
that need array-capture context still require further integration.

Five source/IR tests cover repeat calls, loan propagation/release, consuming captures,
indexed owning environments, invalid inner repeated calls, unsupported boundaries,
assertion publication/reverification and exhaustive allocation failures. Creator
assertions automatically rebuild policies for direct callable-array captures,
including owned captures without loans; late element changes cannot retain stale
Copy permissions. All 162 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and
48 borrow tests pass in ReleaseSafe, and callback-inference (3), closure-flow (1),
build, formatting and diff checks pass. The focused capture/OOM group takes about
two seconds in Debug. Source semantics and runtime representation remain unchanged;
no full frontend/backend or CLI-suite pass is claimed.

Immutable inline struct captures now preserve callable-array element policies
through nested fields. Capture analysis imports a synchronous snapshot of the
creator's existing place facts; it does not retain pointers into the creator or
introduce new runtime storage. Field-precise shared loans protect only the selected
arrays, while consuming a captured array field transfers that field and makes the
closure one-shot. Unrelated sibling owners remain usable. Clone restrictions and
indexed environment rules survive the capture boundary. Assertion reverification
also rebuilds policies for callable-containing aggregate captures.

Four new source/IR tests cover nested iteration, closure clones and loan release,
independent sibling moves, consuming captures, owning element cloning, mutable and
opaque boundaries, stale assertion rejection, atomic replacement and exhaustive
allocation failures. All 166 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR
and 48 borrow tests pass in ReleaseSafe, and callback-inference (3), closure-flow
(1), build, formatting and diff checks pass. The focused record-capture/OOM group
runs in about one second in Debug. Direct callable fields, tagged/array-nested
capture facts, mutable cells and opaque callable-array results remain conservative;
source ownership activation is still pending.

Known direct callable fields now cross immutable struct capture boundaries too,
including nested inline fields. Shared fact import preserves concrete transfer,
one-shot and cloning policies. Copyable function fields are copied without loans
on unrelated owned siblings; reusable owning fields are borrowed until last use,
and consuming a one-shot field moves only that field into a one-shot environment.
Escaping Copy-field captures do not accidentally become borrowed environments.
Borrowed callable fields and opaque/mutable records still reject rather than lose
loan provenance. This does not broaden callable policy joins or callable-return
context inference.

Four additional tests cover Copy-field escape and clones, independent sibling
moves, repeatable owning environments, one-shot consumption, opaque/borrowed
boundaries, stale-policy reverification, atomic assertion replacement and exhaustive
allocation failures. All 170 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR
and 48 borrow tests pass in ReleaseSafe, and callback-inference (3), closure-flow
(1), build, formatting and diff checks pass. No source ownership activation or
full frontend/backend/CLI-suite validation is claimed.

Approved common-capability inference now covers ordinary closure-valued `if` and
`loop` results, not only callable arrays. Continuing yields join move/one-shot,
cloning, borrowed and exclusive-call permissions conservatively; terminal arms
and nested-loop breaks do not contaminate the result. Edge-specific transfers
still move only the selected owning source and leave Copy alternatives reusable.
Reusable owning alternatives remain repeatable but unclonable. Callback target
requirements must remain compatible, distinct unresolved factories still reject,
and existing binding/field reassignments do not acquire wider policies.

Five source/IR tests cover both yield orders, repeated calls and moves, clone
rejection, loop exhaustion/nested breaks, terminal arms, shared/exclusive loans,
callback arguments, stable writes and callable-array insertion. Published IR
assertions automatically rebuild function-valued branch/loop policies; mutation
cannot preserve stale Copy/repeatability permissions. Atomic assertion replacement
and exhaustive allocation failures cover both control-flow forms. All 175 MoveCheck
tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests pass in ReleaseSafe,
and callback-inference (3), closure-flow (1), build, formatting and diff checks pass.
No runtime representation or source ownership activation changes are introduced;
no full frontend/backend or CLI-suite pass is claimed.

Callable replacements now accept more-capable values without changing the
established destination policy. An owning one-shot binding may receive a Copy or
reusable replacement, but remains move-only, one-shot and unclonable. The same
bound check applies to known callable fields and recursive record writes whose
whole-record transfer policy already agrees. It never learns a wider policy from
the last lexical write, conditional replacement or a loop backedge. Reverse writes,
new borrow/exclusive requirements and incompatible callback targets reject.

Five source/IR tests cover consumed-owner restoration, Copy-source reuse, old
owners, conditional/loop replacements, fields, exclusive environments, clone
restrictions, incompatible writes and exhaustive allocation failures. Callable
store assertions now automatically rebuild policies on publication/reverification;
stale metadata cannot authorize an incompatible replacement. All 180 MoveCheck
tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests pass in ReleaseSafe,
and callback-inference (3), closure-flow (1), build, formatting and diff checks pass.
The focused replacement/OOM group is bounded and passes in Debug. Source semantics
and runtime layout remain unchanged; no full frontend/backend/CLI pass is claimed.

Closure factory return inference now uses the approved common capability bound
across separate explicit returns and the implicit final result. Mixed Copy/owning
and reusable/one-shot alternatives no longer depend on whether source control flow
uses an expression or an early return. Returned Copy closures remain clonable;
returned owning environments retain move and clone restrictions. Existing escape,
callback-target and recursive-inference restrictions remain intact; this does not
resolve arbitrary factories or add capture-context-dependent result inference.

Four source/IR tests cover return order, explicit/implicit returns, repeated calls,
cloning, reusable ownership, Copy captures, incompatible callback requirements and
escaping mutable captures. Function-valued call assertions automatically rebuild
return policies; changing a factory return cannot retain stale Copy/repeatability
permissions in its caller. Atomic assertion replacement and exhaustive allocation
failures cover both return forms. All 184 MoveCheck tests pass in Debug/ReleaseSafe,
all 137 IR and 48 borrow tests pass in ReleaseSafe, and callback-inference (3),
closure-flow (1), build, formatting and diff checks pass. No source ownership
activation or full frontend/backend/CLI-suite pass is claimed.

Fieldwise common capability inference now covers inline struct-valued `if`/`loop`
results. Nested function and callable-array fields join their own ownership,
one-shot and cloning bounds; scalar/Copy siblings remain independent. Result
storage is a fresh canonical place with recursive field facts, not an alias of an
arbitrary input. Selected incoming edges transfer the appropriate original owner;
Copy alternatives stay available. Terminal arms and nested-loop breaks do not
contaminate the result. Borrowed callable result fields reject rather than lose
loan provenance, incompatible direct callback targets reject, and unresolved
array-element policies remain unknown rather than granting permissions. Tagged
union payload joins and opaque aggregate result inference are not added.

Six source/IR tests cover yield order, branch/loop/exhaustion results, nested
fields, complementary owning fields, Copy siblings, cloning, reusable environments,
array fields, stable writes and unsupported boundaries. Stale assertion rejection
and atomic replacement are tested with exhaustive allocation failures for both
control-flow forms. Verification automatically rebuilds policies for callable-
containing aggregate results. All 190 MoveCheck tests pass in Debug/ReleaseSafe,
all 137 IR and 48 borrow tests pass in ReleaseSafe, and callback-inference (3),
closure-flow (1), build, formatting and diff checks pass. The combined validation
command timed out during ReleaseSafe compilation after the Debug pass; a separate
ReleaseSafe rerun passed. Independent review found no concrete issues. No source
ownership activation or full frontend/backend/CLI-suite pass is claimed.

Known factory calls now preserve callable-bearing inline struct result policies.
Bounded interprocedural inference joins explicit/implicit returns field by field,
then copies the inferred place facts into independent caller metadata before the
factory analysis is destroyed. Nested fields, callable-array elements, cloning
bounds and Copy siblings survive forwarding through known helper functions.
Ordinary owning arguments still transfer, reusable owning closures stay repeatable
but unclonable, and one-shot fields remain single-use. This extends the same
provisional trait-revisitable inference, not the public callable type system.

Factory guards now include every callable-bearing result layout, including structs
with callable-array fields. Distinct targets cannot select an arbitrary factory
summary merely because their function signatures agree. Opaque callable-bearing
parameters, recursive factories, borrowed result environments and capture-context-
dependent inference remain conservative. Tagged payload/result support is not added.

Five source/IR tests cover conditional/loop/early returns, nested Copy and owning
fields, repeated calls, argument/field moves, cloning, callable-array results,
independent result instances and known forwarding. Automatic assertion rebuilding
catches late changes to factory field policies; atomic replacement and exhaustive
allocation-failure sweeps cover explicit and implicit returns. All 195 MoveCheck
tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests pass in ReleaseSafe,
and callback-inference (3), closure-flow (1), build, formatting and diff checks pass.
No source ownership activation or full frontend/backend/CLI-suite pass is claimed.

Known functions returning direct callable-element arrays now propagate concrete
element and cloning bounds across the call boundary. Explicit/implicit returns
join the approved common capabilities; literal empty returns are neutral regardless
of return order. Normal storage boundaries still invalidate literal-empty facts,
so replacement/backedges cannot retain a false emptiness guarantee. Borrowed
callable storage, unknown inputs, recursive factories and competing factory targets
remain conservative. Arrays still own storage even when every element is Copy;
consuming iteration transfers each move-only environment exactly once.

Six source/IR tests cover Copy indexing/views/clones, source moves and live loans,
conditional/loop/early returns, one-shot calls, reusable owning environments,
forwarding, empty-return order, opaque/borrowed boundaries, stale IR assertions
and atomic replacement. Exhaustive allocation-failure sweeps cover explicit and
implicit returns. All 201 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and
48 borrow tests pass in ReleaseSafe, and callback-inference (3), closure-flow (1),
build, formatting and diff checks pass. This remains provisional callable inference
for the trait/capture redesign. No source ownership activation or full frontend/
backend/CLI-suite pass is claimed.

Whole inline struct replacement now accepts a Copy source when every callable
field fits the destination's established conservative bound. This closes the gap
between replacing one callable field and assigning a more-capable whole struct.
The destination retains move-only/one-shot/unclonable policies after replacement;
Copy source records stay independently reusable. Nested struct/field replacements,
consumed-owner restoration and CFG reinitialization use the same recursive check.
Reverse capability changes, new borrow requirements, incompatible callback targets
and tagged-layout changes still reject. No policy is upgraded from a last write.

Five source/IR tests cover whole/nested replacement, Copy sources and siblings,
old/new owners, consumed-field restoration, conditional/loop writes, weaker bounds,
clone rejection, stale IR metadata and atomic assertion replacement. Exhaustive
allocation failures cover publication and reverification. Callable-bearing aggregate
stores now automatically rebuild policies rather than relying on stale assertions.
All 206 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests
pass in ReleaseSafe, and callback-inference (3), closure-flow (1), build, formatting
and diff checks pass. This remains provisional trait-revisitable inference, with
no source ownership activation or full frontend/backend/CLI-suite pass claimed.

Approved deferral: APIs requiring per-element/per-field callable contracts for
opaque array/struct parameters remain unsupported until distinct function/closure
types are designed with the trait/capture redesign. Do not extend inferred direct-
callback contracts to these aggregate parameters in the interim. Existing direct
callback support and known factory-result inference remain unchanged; concrete
result facts do not supply an abstract parameter contract.

Restricted temporary move-out now accepts stable mutable references directly to
local struct fields, including nested fields and complete selected subrecords.
The producer consumes/restores the canonical selected pointee, not its containing
record, and checks that pointee's layout independently of unrelated callable
siblings. Restoration must still target the whole pointee through the same stable
reference. Borrow-owner exemptions authorize only the exact selected place under
its own reservation; ancestors are never exempted. Field-move assertion checking
rebuilds the producer so stale metadata cannot hide wrong-field restoration.

The existing straight-line/no-observable-effect hole rule is unchanged. Shared,
indexed/snapshot/iteration, rebound, global/captured and callable-dependent targets
remain restricted, as do CFG bodies. Whole-reference `p.field = ...` restoration
paths are not added; take `&record.field` and restore `p.*`. Existing legacy shared-
array checks are preserved, including conservative rejection of simultaneous
mutable references to array-valued sibling fields. Sequential field intervals work.
No deferred aggregate callback-parameter APIs are implemented.

Four source/IR tests cover nested/selected-subrecord extraction, exact restoration,
Copy and owned siblings, repeated/sequential intervals, moved replacement values,
missing/wrong restoration, observable gaps, ancestor loan conflicts, assertion
publication/reverification, atomic replacement and exhaustive allocation failures.
All 210 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests
pass in ReleaseSafe, and callback-inference (3), closure-flow (1), build, formatting
and diff checks pass. An independent static review found no concrete issues. The
IR regression caught overly broad rebuilding of legacy whole-local assertions;
the trigger is now limited to field references, and the affected suites pass.
No source ownership activation or full frontend/backend/CLI-suite pass is claimed.

Ordinary whole-pointee replacement through stable local mutable references now
matches incoming-reference behavior: it does not require opening an ownership hole
first. This includes nested field/subrecord references and normal branch/loop
writes. Incoming values transfer, the selected owner is reinitialized, and retained
owner snapshots are invalidated before replacement. Concrete callable bounds are
preserved, not upgraded. The hole proof now applies only to actual temporary
moves; unrelated stores while a hole is open still reject. Indexed, rebound,
global/captured and shared local targets remain outside this path. Member-store
paths through a parent reference remain a separate gap at this checkpoint.

Five source/IR tests cover owner/field replacement, source moves, nested records,
clone-before-replace, CFG writes, concrete callable bounds, unsupported targets
and observable hole writes. Published local owning-store assertions automatically
rebuild the producer; late stale-snapshot or consumed-RHS uses reject, with atomic
replacement and exhaustive allocation failures for whole and field targets.
All 215 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests
pass in ReleaseSafe, and callback/closure checks, build, formatting and diff checks
pass. No source ownership activation or full frontend/backend/CLI pass is claimed.

Member writes through parent references now compose the reference selection path
with the written member path, including nested fields and references to subrecords.
Stable local references and supported incoming mutable struct references initialize
the canonical selected field; owned RHS values transfer and retained owner snapshots
are invalidated. Scalar writes also receive field events. Exact own-loan authorization
uses both paths, never an ancestor or unrelated sibling. Concrete callable bounds
remain conservative across writes; no abstract aggregate callback contract is added.

Normal member writes work through CFG. An open whole-pointee ownership hole still
requires exact whole-pointee restoration: member assignment cannot fill it, and
unrelated scalar/member effects while a hole is open reject. Indexed and rebound
owning targets remain unsupported. Existing legacy shared-array checks remain intact.

Four source/IR tests cover nested/combined paths, scalar and owned fields, incoming
pointees, CFG writes, RHS moves, callable bounds, whole-hole/indexed restrictions,
ancestor protection, stale snapshot/RHS uses, assertion publication/reverification
and atomic replacement. Exhaustive allocation failures cover parent-reference stores.
All 219 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests
pass in ReleaseSafe, and callback/closure checks, build, formatting and diff checks
pass. No source ownership activation or full frontend/backend/CLI pass is claimed.

Normal owning writes now accept rebound local mutable references when the existing
reaching-reference proof names one exact activation at the loaded capability's
evaluation point. Definite branch/loop writes and later overriding rebinds resolve;
ambiguous merged targets still reject. Previously loaded SSA capabilities retain
their original target after a later slot rebind, including LHS capture before RHS
rebinding. Canonical field paths, destination callable bounds, snapshot invalidation
and RHS ownership follow the actual selected owner, never the lexical last target.
Temporary moves continue using the stricter stable-reference resolver and still
reject rebinding; indexed/snapshot/global/unknown owning targets remain unsupported.

`ReferenceFlow` now exposes its unique-start table internally so owner-transfer
checking reuses the already computed proof rather than running a second solver.
Exact own-loan write authorization and assertion rebuilding use that provenance.
Four source/IR tests cover CFG targets, captured SSA capabilities, nested members,
wrong-owner exemptions, ambiguous/temporary restrictions, concrete policy bounds,
stale snapshot/RHS uses, atomic assertion replacement and exhaustive allocation
failures. All 223 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow
tests pass in ReleaseSafe, and callback-inference (3), closure-flow (1), build,
formatting and diff checks pass. Independent static review found no concrete issues.
No source ownership activation or full frontend/backend/CLI pass is claimed.

Approved and implemented: restricted temporary move/restore intervals may occur
inside CFG functions when each open hole remains within one basic block. The
proof checks exact sole fallthrough while a hole remains open and forbids alternate
incoming edges into the interval. Restoration may be the last instruction before
a merge/backedge, because the hole closes before that edge. An open hole cannot
cross a branch/merge, loop backedge, call, return, panic or observable operation.
Availability analysis still rejects loop-carried reuse of a consumed replacement.

This supports local/selected-field references and incoming mutable parameters in
branches/loops, plus effects or returns after restoration. Existing exact-target,
inert-transport, shared/indexed/snapshot/rebound-target, callable-pointee and global/
capture/forwarding restrictions are unchanged. This is not a general path-sensitive
hole proof: restoring on every branch after a move before the branch still rejects.

Five new source/IR tests cover branch-local and loop-local intervals, nested fields,
early return after restoration, fresh versus reused RHS owners, missing restoration,
control-flow boundary escapes and observable/terminating effects. IR tests cover
restoration at a block tail, forged incoming edges, late region mutations that skip
restoration, automatic assertion rebuilding, atomic replacement and exhaustive
allocation failures for branch/loop and tail/non-tail cases. Legacy whole-function
CFG rejection fixtures now assert the approved block-local successes. All 228
MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests pass in
ReleaseSafe, and callback-inference (3), closure-flow (1), build, formatting and diff
checks pass. Focused new tests/OOM sweeps run below one second in Debug. Independent
static review found no concrete issues. No source ownership activation or full
frontend/backend/CLI-suite pass is claimed.

Source-free IR prerequisite: ordinary writes through mutable references may now
select canonical global storage, including selected fields and member paths. The
shared write resolver still requires one exact reaching activation and rejects
shared/indexed/snapshot/iteration targets; temporary move resolution remains local
and never authorizes a global hole. Global writes initialize only their canonical
selected place, consume incoming owners, invalidate retained snapshots and keep
other loans live. Exact own-loan authorization never exempts a containing ancestor.
No cross-call global move state or new callable contracts are inferred.

The frontend still rejects global reference expressions with `unsupported_borrow`.
That guard is deliberately preserved, not silently relaxed by the IR prerequisite.
A source-boundary test covers whole/field/rebound/move-out attempts. Direct IR
publication/reverification tests cover whole-global, selected-field and member
writes, canonical repeated global IDs, no global consumes, ancestor protection,
stale snapshot/RHS uses, global-RHS move rejection and global-hole rejection.
Atomic replacement and exhaustive allocation failures cover all three forms.
All 230 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and 48 borrow tests
pass in ReleaseSafe, and callback-inference (3), closure-flow (1), build, formatting
and diff checks pass. The focused global tests/OOM sweeps run in about two seconds
in Debug. Independent static review found no concrete issues. No source ownership
activation or full frontend/backend/CLI-suite pass is claimed.

Approved deferral: source-level global borrowing remains unsupported, including
function-local borrows. Preserve the frontend's `unsupported_borrow` guard; do not
introduce global reference forwarding, storage, returns or escape rules. The source-
free IR ownership prerequisite remains implemented, but does not approve any of
those source APIs. Revisit global borrowing with lifetime/escape and global-safe
parameter contracts that preserve the no-global-move-out rule.

Borrowed array length queries now use the same bounded non-owning read protocol
as explicit adjacent clones. `@len(p.*)` reads the canonical pointee without moving
it or opening a hole. The borrowed descriptor must have one user, immediately
following the read in a single-entry fallthrough interval; only the Copy length
escapes that interval. Local/incoming shared or mutable references, selected
fields, freshly captured indexed references and proven borrowed-iteration elements
are supported. Existing indexed snapshot/capture boundaries remain unchanged.

This does not turn stored `let alias = p.*` values into borrowed descriptors, permit
length queries through stale indexed captures, or allow observations during another
open ownership hole. General formatting/calls/projection observation are not added.
Global source borrowing and aggregate callable-parameter APIs remain deferred.

Four source/IR tests cover owner reuse, move rejection, readonly/mutable/incoming
references, fields, indexing, borrowed iteration, CFG, stored aliases, stale captures
and open-hole restrictions. Shared borrowed-user classification lets assertion
reverification reject both extra users and lost length-query adjacency; exhaustive
allocation failures and atomic assertion replacement cover local and incoming
queries. Revalidation is scoped to length users, preserving existing clone-only
trigger behavior. All 234 MoveCheck tests pass in Debug/ReleaseSafe, all 137 IR and
48 borrow tests pass in ReleaseSafe, and callback-inference (3), closure-flow (1),
build, formatting and diff checks pass. A combined validation command timed out
during ReleaseSafe compilation after a passing Debug run; separate final runs pass.
The focused new tests/OOM sweeps run below one second in Debug. Independent static
review found no concrete issues. No source ownership activation or full frontend/
backend/CLI-suite pass is claimed.

This is not source-level move enforcement yet: lowering must emit ownership
access events at the actual transfer/evaluation points, resolve captures and
one-shot calls, and combine availability with borrow lifetimes. Partial-place
moves and place identity/projection need integration too. No current alias checks
have been removed, `[]mut T` is not retired yet, and `let b = a` still has the
previous runtime/source behavior until the coordinated migration is enabled.

## Previous implementation and validation history

The previous shared-array value model is active in the frontend, C backend and
whole-program borrow checker. Ordinary transfers share array object handles;
recursive detachment is explicit with `@clone`. Readonly borrowed array views are
implemented. The core implementation sequence and clear large-aggregate call-site
migrations are delivered. Mutable/escaping views and reference-taking collection
callbacks remain explicitly deferred. Broader validation is not yet fully clean.

## Current closeout status

- Migrated old frontend/lowering fixtures to explicit writable array capabilities,
  shared-handle transfers, stable pre-index/RHS targets, explicit independent
  clones and readonly slice views. Positive coverage replaces obsolete rejection
  cases for range printing, nested membership and supported field borrowing.
  Rebinding a captured handle is distinguished from mutating its retained object.
- Fixed an actual effect-proof gap: an implicit root equality hook on an operand
  with no array-bearing layout may now run during an exclusive array loan only
  when its known transitive reads **and** writes are disjoint from the borrowed
  source. Callback source reads/writes and unknown/extern effects still reject;
  array-bearing structural traversals remain conservative. A generated-C
  regression forces GC while a hook rebinds the captured source handle, proving
  that iteration keeps the original object alive and visits it exactly once.
- The slow boxed-owner equality regression was exhaustive OOM replay, not an
  observed infinite loop. It retains all 208 ordinary cases and 11 independent
  representative exhaustive OOM sweeps (546 counted allocation sites instead of
  replaying 6,776 sites across the whole matrix). Measured standalone execution
  dropped from over 106 seconds to 0.23 seconds in Debug and below 0.01 seconds
  in ReleaseSafe; forged-cycle and conflict-span checks remain.
- Current validation: all 45 borrow-checker and 9 call-effect tests pass in Debug
  and ReleaseSafe; all 132 IR tests pass in ReleaseSafe. Thirty focused frontend
  tests pass in Debug, with migrated groups also checked in ReleaseSafe. Generic
  capability/query regression passes in both modes. The forced-GC equality test
  passes strict C/UBSan at O0/O3. Focused memory CLI gates pass 442/442 steps.
- No complete full-unit or updated full-CLI pass is claimed. Lowering's only two
  remaining failures are duplicate generic-layout diagnostics (167/169 owning
  tests pass in ReleaseSafe; the Debug build-runner reports 168/170 including its
  root test). Full ReleaseSafe frontend is 256/261: qualified-global query,
  duplicate TypeOf diagnostics, an obsolete constructor-comma rejection,
  `@max(true)` escaping a diagnostic path, and an unconstrained-operand diagnostic
  expectation remain separate follow-ups. Assertions were not relaxed to hide
  those failures. Broad CLI runs exceeded 240 seconds; no orphan compiler/test
  processes remained after timeout. Formatting and diff checks pass.
- Next closeout work is those remaining frontend diagnostics/fixture issues and
  bounded broader validation, not new memory APIs or optimization. Earlier full
  CLI counts below are historical checkpoints, not results for this revision.

## Historical implementation checkpoints

- Array capability parser/AST and canonical type metadata distinguish `[]T` and
  `[]mut T`. Referent capability checks and independent binding mutability are
  enforced independently of handle rebinding.
- Explicit writable-to-readonly **top-level value** weakening is implemented in
  `BodyChecker` and `GenericFunctions`, lowering via zero-copy `Ir.array_readonly`.
  Child types remain exact; nested conversions, function-signature variance and
  readonly-to-writable upgrades reject. Bare generic `T` preserves the entire
  capability; readonly `[]T` patterns may accept writable outer handles.
- The binding/capability table below is enforced. Unannotated `let` arrays infer
  readonly, `let mut` arrays writable; readonly sources cannot be upgraded. Fresh
  literals, clones and concatenations accept writable context. Ordinary `[]T`
  parameters are readonly; `[]mut T` permits mutation independently of rebinding.
  Array element references follow the array capability, whole-handle references
  follow binding mutability. Library builders and fixtures have been migrated.
  The emitter now represents arrays as one-word handles to stable shared headers;
  ordinary transfers now share those handles.
- `tests/array-capabilities.nov` / `zig build test-cli-array-capabilities` cover
  readonly arguments, returns, `@as`, exact/pattern generics, callback invariance,
  effect-free queries, direct bindings/expressions and nested constructor fields.
  The gate includes actual default/debug/release Nov tests, semantic and emit-C
  rejection checks, capability inference and mutation restrictions, without
  asserting future alias visibility. Mixed-capability conditionals pass.
- `@clone(value)` explicitly opts into detachment:
  exactly one ordinary operand, recursive array/struct/active-union detachment,
  shared immutable string bytes and closure environments, and void forwarding.
  Backend cloning now memoizes array identities across the entire operation,
  preserving repeated aliases within the detached result (including across
  readonly/writable handles and active aggregate payloads).
- Expected annotations may select a fresh clone's top-level array capability;
  nested child types remain invariant. Reference rejection is approved below.
- `tests/clone.nov` and `zig build test-cli-clone` cover default/debug/release,
  formatting, semantic checks, C emission, rejection cases, single evaluation,
  effect-free type queries, nested aggregates and shared mutable closure state.
- `ArrayAliases.zig` provides CFG-aware outer-array identity sets, reservation
  snapshots, slot rebinding/joins and conservative unknown aliases. The production
  `BorrowCheck.checkSharedArrays` proof uses these in both raw-loan and reference
  dataflow paths. `CallEffects.zig`
  permits statically known scalar-only calls during array loans, including scalar
  reference writes and safe recursive SCCs. Array-bearing, extern, unknown callback
  and implicit-hook effects remain conservative. Summaries require complete callee
  bodies and must be rebuilt after IR/type/hook changes. Boxed or borrowed callback
  slots are not mistaken for immutable statically known call targets.
- Readonly-loan call summaries now permit array reads and writes to proven fresh
  private builder arrays, while rejecting mutations of possibly external/shared
  objects. Actual callback targets flow through helpers and higher-order wrappers;
  unknown/extern calls and unresolved user hooks remain conservative. Source-aware
  readonly proofs now compare transitive writes against the actual borrowed array:
  traversing a clone while a callback mutates its original is allowed, including
  through higher-order wrappers. Actual source mutation still rejects. Unknown
  callbacks taint incoming array flow rather than proving false disjointness.
  Origin columns cover fresh array-bearing sites only; type properties use a
  finite fixed point rather than recursively expanding shared record layouts.
  These rules are used by production traversal and element loans.
  `checkSharedArraysWithEffects`
  lets all body checks reuse one complete-IR snapshot; publishing bodies or
  changing types/hooks requires rebuilding it. `checkSharedProgram` rejects
  incomplete non-extern bodies and checks the completed program using one snapshot,
  returning the owning function and source-qualified conflict spans. Tests cover
  late body publication, declaration-order independence and allocation failures.
  Global storage canonicalization now lives in the common checker so both shared
  and legacy paths protect repeated global slots and hidden scalar-call accesses.
- `CallableFlow.zig` propagates function-handle targets across actual callsites,
  formal parameters, captures, returned callbacks, higher-order wrappers and
  recursive SCCs. Unknown/escaped handles remain conservative; signatures alone
  are not treated as proof of a callback's effects.
- The emitter now uses `runtime/shared_array.h`: one-word handles to stable
  GC-managed headers, independently allocated empty identities and traced backing.
  Roots and element layouts trace the header, not a backing pointer. Runtime clear
  and `+=` mutate the header; `+` creates a fresh outer object with shallow children.
  Explicit clone memos use object identity, including empty arrays. The standalone
  shared extend/concat helpers are ready. Unit-result `Ir.array_extend` now lowers
  to in-place shared-object extension with shallow element handles; its verifier
  requires a writable target and identical child types, allowing readonly RHS
  handles. Borrow/effect analyses classify it as an object write, including
  transitive callback effects. Source-free regressions cover aliases, self-extend,
  readonly sources, nested child sharing, GC and O0/O3. The frontend now uses
  `array_extend` for `+=` without writing the snapshotted handle back into a
  variable that RHS evaluation may have rebound.
- Ordinary assignments, arguments, returns, captures and aggregate construction
  have no implicit recursive copy boundaries. Defaults are materialized per
  constructor. Operator and stringify hooks may accept shallow values or exact
  readonly references to evaluated snapshots; implicit equality/extrema support
  those readonly comparator parameters too.
- Lowering publishes structurally valid bodies before inferring whole-program
  effects. Final proof failures emit qualified source diagnostics and roll back
  function publication instead of leaking partial executable IR. `Ir.verify`
  applies the same shared proof to source-free backend input.
- Callable flow includes aggregate fields/elements and implicit operator/formatting
  calls. Unknown callable cells remain conservative, but do not invent foreign
  environments in a closed program. Exclusive calls need disjoint read and write
  effects; readonly calls need disjoint writes. Nested layout provenance remains
  conservative where exact object identity is unavailable.
- Reference iteration retains its evaluated object in a private rooted handle.
  Rebinding a captured source variable does not redirect later element borrows;
  mutations of the actual traversed object remain forbidden.
- `tests/shared-arrays.nov` and `zig build test-cli-shared-arrays` cover runtime
  alias visibility, rebinding, snapshots, callbacks, readonly overlap, source
  mutation rejection and generated equality/extrema-hook safety. The full CLI
  suite passed with a fresh cache; focused effect/callable/traversal and GC/backend
  tests pass. Full unfiltered unit validation remains incomplete.
- Reference fixtures now use writable array capabilities for element mutation and
  explicit `@clone` for independent snapshots. Generated-C forwarding tests cover
  both shared results and detached clones under forced GC at O0/O3. CLI coverage
  includes overlapping readonly arguments through the same reference, direct
  borrows and aliased array handles; mixed mutable/readonly overlap still rejects.
  Focused reference-parameter (14), rebinding (11), explicit-reference (5) and
  field-autoderef (5) tests pass, as does the full CLI suite. The broader automatic
  method-dereference unit filter exceeded 120 seconds; no pass is claimed for it.
- Older clear/default/collection backend fixtures now use explicit clones for
  detached snapshots, shared-array C layouts and known Nov callback instrumentation.
  Compound stores retain the pre-index object without restoring a rebound binding;
  sibling writes through that shared object remain visible. The stdlib guide now
  documents shallow transfers, readonly overlap and the copied-slice gap.
  All 6 `array_clear`, 9 default-frontend and 64 of 65 array-backend tests pass;
  the remaining allocation-retry test exposes missing GC retry for clone memo
  scratch allocation. Full CLI passes; broad backend validation timed out at 120s.
- Clone memo scratch allocation now collects and retries once before panicking,
  matching managed allocation policy. Source roots and earlier memo entries retain
  the recursive graph through retries; cleanup removes scratch roots/allocations.
  Transient-failure topology/cleanup and permanent-exhaustion tests pass at O0/O3.
  The remaining loop/managed-array fixtures now use explicit capabilities/clones
  and distinguish a rebound variable from its retained store target. All focused
  array-backend and value-clone tests, plus the full CLI suite, pass.

## Previous shared-handle value semantics (superseded)

| Type | Assignment and ordinary argument passing |
| --- | --- |
| Scalars (`bool`, integers, floats, `rune`), enums, ranges | Copy the value |
| `str` | Copy the descriptor; share immutable UTF-8 bytes |
| Arrays | Copy a handle to the same shared array object |
| Structs and unions | Copy fields or active payload; array fields remain shared handles |
| Functions and closures | Copy the handle; share the captured environment |

Returns, captures, defaults, and aggregate construction must follow the same
rules. Size must not silently change a type's language-level semantics.

`str` currently has a three-word descriptor (24 bytes on a 64-bit target), so
passing it by value remains appropriate. Sharing immutable bytes is safe.

## Previous array capabilities and binding mutability (superseded)

- `[]T` is a readonly array handle.
- `[]mut T` is a writable array handle.
- `let` versus `let mut` controls rebinding, independently of array access.

| Declaration | Rebind the variable | Mutate the shared array |
| --- | --- | --- |
| `let a: []T` | No | No |
| `let mut a: []T` | Yes | No |
| `let a: []mut T` | No | Yes |
| `let mut a: []mut T` | Yes | Yes |

Fresh literals infer readonly handles under `let`, writable handles under
`let mut`. Explicit annotations control the capability independently.

```nov
let a = [1, 2]     ; []int
let mut b = [1, 2] ; []mut int

let mut invalid = a   ; error: readonly access cannot become writable
let mut c = @clone(a) ; valid: fresh independent array
```

Writable handles may weaken to readonly handles, never the reverse. Inference
must not upgrade an existing readonly handle. Ordinary array parameters are
readonly unless explicitly annotated `[]mut T`.

```nov
let append = (items: []mut int, value: int) {
    items += [value]
}
```

Here `+=` mutates the array object; it does not rebind the parameter. Replacing a
caller's handle remains a distinct operation requiring an explicit mutable
reference, such as `&mut []T`.

Readonly means no writes through that handle, not frozen contents. Changes made
through a writable alias are visible through readonly aliases.

## Shared array objects

Array identity, length, capacity, and backing storage belong to one shared
object, rather than independent descriptors that merely share element memory.

```nov
let mut a = [1, 2]
let b = a

a[0] = 9
a += [3]
@println(b) ; [9, 2, 3]

a = [99]
@println(b) ; [9, 2, 3]
```

- Index writes, `+=`, and `@clear` mutate the shared object.
- Assignment with `=` replaces only the destination binding.
- Array `+` creates a new outer array, leaving both operands unchanged. Element
  values follow ordinary value semantics; nested array handles remain shared.
- Use `@clone` for an independent snapshot.

## Explicit recursive cloning

`@clone(value)`:

- Arrays get independent storage, recursively cloning their elements.
- Preserve internal alias relationships: if two source paths point to the same
  array, their cloned paths point to one cloned array, not two independent clones.
  Distinct `@clone` calls use separate memos and do not share cloned objects.
  This is an approved observable rule, not an optional optimization. Strings and
  closure environments remain the intentional sharing exceptions listed below.
- Structs and unions recursively clone fields or the active payload.
- Scalars, enums, and ranges retain the same values.
- Strings may share immutable bytes; redundant byte allocation is unnecessary.
- Functions and closures retain their existing identity and shared environment;
  arbitrary captured state is not recursively duplicated.

Approved reference rule: reject reference operands with `unsupported_borrow`.
Use `@clone(p.*)` to clone the borrowed ordinary value explicitly. Apply this
rule in generic callbacks and unevaluated `@TypeOf` queries too. Cloning must not
turn a borrow into ownership, extend its lifetime, or duplicate exclusive mutable
access. Void operands are evaluated once and forwarded as void.

An expected `[]mut T` or `[]T` annotation may select the fresh top-level array
clone's capability. Nested child types remain invariant; cloning is not a
recursive capability conversion.

Ordinary transfers no longer recursively copy arrays. The backend retains copy
helpers for explicit clone and legacy source-free copied-slice fixtures only;
source slicing borrows a view. Last-use copy elimination does not change ordinary
sharing semantics.

## Static borrowing across aliases

Approved iteration rule: ordinary value iteration holds a readonly borrow of each
array source for the whole traversal. Element replacement, clear and resizing
through any alias are forbidden. Reference iteration holds the appropriate
readonly or exclusive borrow. This includes mutation through callback captures:
`std.array.map(items, (item) { @clear(items); item })` must reject. Infer and
propagate callback effects across function boundaries rather than rejecting all
callbacks. Traversal borrows end before the exhaustion/else branch.

`borrow_start` now carries a verified readonly/writable permission. The frontend
emits it from annotations and array capabilities; IR rejects readonly stores,
mutable argument upgrades and permission-changing reference rebinding. The
production shared checker permits overlapping readonly loans and readonly
accesses, checks argument/rebind permissions in both CFG paths, and uses inferred
readonly callback effects. Loop lowering now emits unit-typed `array_loan` and
`loan_use` metadata after evaluating sources and checking zip lengths. Condition
uses keep source loans live across traversal, ending before exhaustion/else;
element and continuation references identify their verified parent traversal.
The emitter erases this metadata without runtime borrowing. `TraversalLoans.zig`
verifies these lifetimes in the production shared checker, including readonly/
exclusive zip combinations, authorized element references, aliases, callback
writes, last uses and exhaustion. Incoming handles are distinguished from fresh
private builders; unrelated child types cannot alias. User whole-handle references
remain binding borrows, distinct from element/object loans.

The production checker also guards compiler-generated array traversals used by
formatting, structural equality, membership and array extrema, even in bodies
without explicit loop/reference loans. Nested user hooks must be proven not to
mutate external arrays; private builder mutations are allowed. This initially
conservative restriction protects cached backing pointers, including through
nested struct/union fields. Root custom formatters/comparators remain ordinary
calls rather than being mistaken for generated container traversal. Flat nominal
hooks and extrema comparators may write proven-unrelated objects; nested array
layouts retain a conservative transitive-hook restriction.

Use Rust-like static borrowing, tracking actual object identity across aliases,
aggregate fields, and function boundaries rather than variable spelling alone.

- Multiple readonly loans may coexist.
- Mutable loans require exclusive access.
- Mutation or resizing through any alias must not invalidate an active element
  reference or borrowed view.
- End loans at scope exit or provable last use.
- Reject access the compiler cannot prove safe; GC is not an aliasing proof.

Writable array handles are capabilities, not themselves exclusive `&mut` loans.
Their operations must respect active loans. Existing reference escape restrictions
must not be relaxed implicitly by this change.

## Borrowed array views

Approved: array slicing always produces a borrowed view, never an implicit copy.
`items[1..3]` borrows that region of `items`; `@clone(items[1..3])` creates an
independent owned array. This applies to every supported slice-bound form,
including omitted bounds, negative bounds, and inclusive `..=` bounds. Mutability
or context must not silently change a slice into a copy.

Approved initial design:
- `&[T]` is a readonly borrowed view, distinct from owning `[]T` / `[]mut T` and
  from `&[]T`, which borrows an array-handle binding. Mutable `&mut [T]` views and
  their construction syntax remain deferred.
- Views are local and call-scoped. Returning, capturing, storing in aggregates or
  globals, and exposing them through the C ABI are unsupported initially.
- Protect the whole snapshotted source object from mutation/resizing while a view
  is live; do not infer disjoint regions. Rebinding the source binding does not
  redirect an existing view.
- Support indexing, iteration, `@len`, printing and `@clone(view)` to an owned
  array. No append or clear through a view. Readonly collection helpers should
  accept both owned arrays and views without implicit element copies.

Implemented initial slice:
- Parsing/formatting and canonical type metadata distinguish views from owning
  arrays and handle references. View elements must be ordinary storable types.
- Every source array slice lowers to `array_view_slice`, not legacy copying
  `array_slice`. The source handle precedes once-only bound effects; bounds
  normalize afterward, and construction activates the readonly loan.
- `ViewFlow.zig` derives carrier provenance/liveness from IR, including slot
  overwrites, SSA snapshots, incoming parameters, aliases, subviews and CFG loops.
  `TraversalLoans` reuses whole-owner readonly permissions without trusting
  frontend `.loan_use` metadata. Array/callback/call-effect flow carries owner
  identity across calls; unknown effects remain conservative.
- C descriptors retain a real rooted header pointer plus native unsigned start
  and length, never an interior GC root. Construction/indexing/length/subslicing
  allocate no element storage. `@clone(view)` currently materializes a shallow
  array then recursively clones it; eliminating that temporary is deferred.
- Readonly `std.array` inputs take `&[T]`; owned arrays contextually borrow their
  full contents. Callback signatures remain invariant, and typed helper aliases
  must use view parameters. `reduce` traverses a borrowed tail without copying.
- Global known-data expressions may consume temporary views with `@len`/`@clone`,
  but cannot store one. View-valued `if`/`match` and loop break/else results now
  work with exact child types and explicit contextual owned-array borrowing.
  Edge-specific phi liveness protects every possible source after a merge without
  leaking arm operands into sibling paths. Loop-result aliases retain every
  possible break/else owner. View equality, reference iteration, mutable views and
  escaping views remain unsupported.

Validation: the full CLI suite passes, including default/debug/release and
relocated stdlib checks. The view-selected unit group passes 19/19; direct
IR-derived borrow-safety tests pass in Debug and ReleaseSafe, resolver and known
global slice tests pass, and standalone runtime tests pass O0/O3 with UBSan.
Coverage includes OOM, aliases, slot overwrites, loops, callbacks, extrema hooks,
bounds, empty views, source rebinding, clone topology and forced GC. Repeated
helper calls exclude per-activation private-builder writes from external effect
summaries; unknown/escaping effects still fail closed. Generic borrowing arguments
wait for actual array constraints/defaults instead of prematurely inferring views.
`tests/array-views.nov` has nine executable tests; `tests/array-slices.nov` retains
five. `examples/collections.nov` demonstrates a view and explicit editable clone.

Broad backend and broad `view` unit filters exceeded 120 seconds. A cold full
CLI run also exceeded 240 seconds before its cached rerun passed. No full
unfiltered-unit pass is claimed. Context-insensitive callback summaries can still
conservatively reject safe calls when one specialization has different callback
effects at different call sites.

Merge follow-up validation: focused inference/backend merge tests and source-free
view safety tests pass, including OOM sweeps, empty/terminal arms, nested merges,
loop-carried aliases, ignored exits and later argument mutation. Generated-C tests
retain managed owners across inner region lifetimes and forced GC, with allocation
blocked during selection/read at O0/O3 with UBSan. Existing source-free escape
restrictions remain enforced. Full CLI validation passed on the cached rerun;
the unfiltered borrow suite exceeded 120 seconds and cold CLI runs exceeded
240 seconds, so no broader unfiltered-unit pass is claimed. Explicit clone result
contexts retain the operand's merged-view shape and exact element width; focused
frontend OOM coverage checks that no implicit array copies are introduced.

### Readonly views in string helpers

`std.string.join` now takes `&[str]`; `std.string.fromBytes` and its private
UTF-8 validator take `&[u8]`. Owned arrays borrow contextually, and slices/subviews
pass directly without copying elements. Concrete function aliases must name the
view parameter; owned-array and view-taking function signatures remain invariant.

The existing `@stringFromBytes` accepts owned byte arrays and readonly byte views.
It validates only the selected window and copies valid bytes into independent
immutable `str` storage. Invalid bytes outside the window do not matter; cutting
through a scalar is invalid UTF-8. Empty windows are valid. The conversion retains
the whole owner's loan through its last read; mutation can resume afterward.
`@TypeOf` checks conversion types without executing validation or adding loans.
Only the view's managed owner is rooted, never an interior data pointer. No new
builtin, implicit element clone, mutable view or escaping view was introduced.

Validation: string conversion and join suites pass 11/11 and 7/7 respectively;
`test-cli-string-conversions` and `test-cli-collection-helpers` pass including
relocated installs and all modes. Direct frontend and generic-inference filtered
runs each pass 8 tests; direct IR validation and ReleaseSafe borrow-consumer tests
pass. Focused generated-C tests cover strict warnings, O0/O3, UBSan, forced GC,
allocation retry/OOM, selected-window validation and result independence. Fixed
an unused descriptor demand for `array_set`, which does not use a layout descriptor.
Full `test-cli -j6` passed on its cached rerun after the first run exceeded 240
seconds. Zig formatting and diff checks pass; no unfiltered-unit pass is claimed.

## Large structs and unions: migrate call sites

Keep structs and unions passed by value by default, but encourage explicit
references when copying their inline representation would be inefficient.

Audit checkpoint:
- `Parcel.status` in `examples/types.nov` reads the larger parcel through
  `&Parcel`; mutation already uses `&mut Parcel`.
- `Processor.apply` in `tests/storable-fields.nov` now takes `&Processor`, and
  inspection of `Result(Processor, str)` uses an explicit readonly union reference.
  Echo/value-copy tests remain intentional. A captured shared owner is explicitly
  snapshotted before a callback-bearing readonly call where the current checker
  cannot prove hidden cell access safe.
- The current stdlib primarily passes scalars, string descriptors and array
  handles, which should stay by value. Generic value/ownership helpers and
  Result/Option methods retain their existing contracts, including calls on
  temporary results. Migrating readonly generic receivers must not break those
  calls; borrowed-temporary receivers remain unsupported.
- Ordinary struct field borrowing now supports local/nested fields and fields of
  local array elements, including reference receivers and effect-free method type
  queries. Field capabilities retain whole-owner loans rather than field splitting.
  Tagged payloads, reborrows, temporaries, globals and escaping references remain
  unsupported. `tests/field-borrows.nov` and `test-cli-field-borrows` cover these
  boundaries, along with source-free path typing, C layout/GC and OOM tests.
- The follow-up audit migrated `Report` inspection in `tests/storable-fields.nov`
  and the `Result(int, str)` reader in `tests/match-payloads.nov` to readonly
  references. Their CLI suites pass in all configured modes. Echo/identity,
  aggregate-copy assertions and generic Result/Option contracts stay by value.
- Readonly-reference stringify receivers are approved and implemented:
  exact `(Owner) -> str` and `(&Owner) -> str` remain the only hook signatures;
  mutable references and different referent types reject. Implicit calls borrow
  already-evaluated values, including temporaries and nested fields/elements/active
  payloads, only for the call. Receiver storage and managed owners remain live;
  existing rules prevent copying/capturing/storing/returning the reference.
  Top-level hooks convert before the next print argument/placeholder; nested hooks
  execute once in traversal order. Queries check signatures/visibility without
  effects, method publication or body demands. Implicit reference contents feed
  callable/array effects so receiver writes or hidden callbacks cannot evade live
  view/traversal protections. `Parcel`, `Processor`, `Profile` and `Custom`
  formatters now take readonly references. Existing value formatters still work.
  Validation: full CLI passes 4,092/4,092 steps after a cached rerun (cold run
  exceeded 240 seconds). Focused ReleaseSafe frontend/query tests pass 6 each;
  IR signature/escape and source-free borrow/callback tests pass, including OOM
  sweeps. Strict generated C passes O0/O3 with UBSan and forced GC for nested and
  temporary receivers; the aggregate-formatting regression now uses known scalar
  Nov instrumentation rather than an unsafe unknown extern callback. Formatting
  and diff checks pass. No unfiltered-unit pass is claimed: a broader printing
  selection retains unrelated stale capability/range/equality expectations and
  an existing `@max(true)` diagnostic-path failure; a broad readonly IR selection
  timed out. Narrow IR/borrow runs pass.
- Readonly-reference operator parameters are approved and implemented. Each
  parameter independently accepts `T` or `&T`; operator lookup and duplicate
  identity strip one readonly reference. `(Entry, Entry)` and `(&Entry, &Entry)`
  therefore conflict, with no reference/value precedence. Mutable-reference
  parameters, source reference operands, borrowed views and reference returns
  remain unsupported. Operators borrow already-evaluated snapshots for the call
  only, after both operands execute in source order and before any comparison
  argument reversal. Temporary storage and managed owners remain rooted; existing
  reference escape rules remain enforced. Implicit structural equality/membership
  and extrema handle value/readonly parameter combinations and propagate actual
  array/callback aliases into hook effects, preserving view/traversal protection.
  Concrete generics, contextual literals, public visibility and effect-free
  queries use the same normalized rules. Large `Entry` ordering hooks in both
  extrema suites now take readonly references. Intentional by-value hooks remain.
  Validation: full CLI passes 4,106/4,106 steps on its cached rerun after the cold
  run exceeded 240 seconds. `tests/operators.nov` passes 9 tests and mixed operators
  7; operator/mixed/equality/extrema/array-extrema CLI gates all pass. Direct
  ReleaseSafe frontend, query, declaration, IR and borrow tests pass, including
  normalized duplicates, contextual literals and OOM sweeps. The readonly-operator
  unit group passes 8 tests and structural equality 15; generated C covers all
  four value/reference comparator combinations at O0/O3 with UBSan and forced GC.
  Source-free view/traversal tests retain hidden callback and nested-array alias
  effects. Formatting/diff checks pass. No unfiltered-unit pass is claimed:
  broader runs retain unrelated traversal/capability fixture failures and timeouts;
  unknown extern effects are not exempted to make those fixtures pass.
- Reference-taking collection callbacks are explicitly deferred by the user.
  Do not add `std.array.sortRef` yet. Changing existing `std.array.sort` to take
  readonly-reference comparator parameters by default is another possible future
  choice, not an approved change. Keep its current API for now; this does not
  block completion of the shared-array memory rework. Operator support does not
  change ordinary function-argument borrowing.
- Indexed array-field writes/compounds and indexed child clear now work through
  named record references, including nested fields and explicit/implicit field
  dereference (`p.*.items[i]` / `p.items[i]`). `[]mut T` controls object mutation
  independently of record-reference mutability; field replacement still requires
  a mutable record reference. The existing shared handle is selected before index
  and RHS effects; field/owner/reference rebinding cannot redirect the pending
  operation, and no handle is written back. Indexed child clear selects its child
  from the retained outer handle after index evaluation. No new field/element loan
  or reference-escape support is introduced; bare `p[i]` still needs explicit `.*`.
  Hidden alias/view/element-loan and callback conflicts remain conservative.
  Query/inference checks match executable places without runtime effects.
  `tests/array-fields.nov` now has eight tests. Its CLI gate and the field-borrow,
  shared-array, slice and view gates pass. Direct ReleaseSafe frontend (3) and
  reference-field query/inference (6) tests pass, including allocation-failure
  sweeps. Source-free generated-C tests pass at O0/O3 with strict warnings, UBSan
  and forced GC after dropping the target's last field reference. Full CLI passed
  4,072/4,072 steps on its cached rerun after a cold timeout; no full unfiltered
  unit pass is claimed (a broad generic suite also timed out).
- Indexed borrows retain the evaluated array handle before index evaluation, so
  rebinding the source inside the index cannot redirect the target. The rooted
  SSA snapshot retains storage; the original owner still sets lexical lifetime.

The audit's clear large-aggregate call sites in `lib/`, `examples/`, and `tests/`
have been migrated where existing APIs permit it: use `&T` for readonly access
and `&mut T` for mutation. Keep declarations and call sites consistent, preserve
intentional by-value tests, and do not silently change generic ownership-helper
or callback contracts. Reference-taking collection callbacks remain deferred.

Judge cost from the complete inline layout, including nested fields and payload
representation, not field count alone. Array/string handles do not imply copying
their entire backing storage. No fixed size threshold has been approved; use
clear cases and document the guidance without making semantics size-dependent.

## Delivered implementation sequence

1. Add array capability syntax, AST/type representation, inference, weakening,
   generic compatibility, type printing, and diagnostics. Syntax/metadata and
   top-level value weakening, literal capability inference and independent
   binding/object mutation enforcement are implemented.
2. Shared array objects, IR, C emission, GC tracing, globals, indexing,
   concatenation, append and clear are delivered.
3. Implement `@clone` (incremental builtin delivered); remove implicit recursive
   copying with the shared-array runtime and production borrow-proof migration
   (delivered).
4. Alias-aware borrowing across shared arrays, function boundaries and implicit
   hooks is delivered; shared mutation retains the corresponding safety checks.
5. Stdlib, example and clear large-aggregate reference migrations are delivered,
   including defaults, closures, generics and effect-free `@TypeOf` queries.
   Unit-fixture cleanup and broader validation remain tracked above.
6. Readonly local/call-scoped borrowed views are delivered; mutable and escaping
   views remain future work.

Validate alias visibility, rebinding, capability weakening, recursive clone
independence, borrow conflicts through hidden/nested aliases, GC rooting, and
consistent default/debug/release behavior. Replace tests asserting obsolete
implicit-copy semantics, while preserving explicit-clone independence coverage.

## Deferred work

- Source-level global borrowing is deferred, including function-local borrows.
  Keep `unsupported_borrow`; forwarding, storage, returns and escaping global
  references require future lifetime/global-safe contracts. Existing source-free
  IR replacement checks remain implemented without enabling these APIs.
- Callable-array/struct parameter APIs requiring per-element/per-field callable
  contracts are deferred until distinct callable types and their trait/capture
  contracts are designed. No interim aggregate-parameter inference is approved.
- Reference-taking collection callbacks, including a separate `sortRef` versus
  reference-by-default `sort`, are postponed; neither API change is approved.
- Prefer stack storage for nonescaping values where possible; broader escape
  analysis and stack promotion are deferred optimizations. Scalars and inline
  aggregates already need no intrinsic heap allocation. Placement must preserve
  alias identity, closure capture semantics, and reference lifetimes.
- Copy-on-write remains a deferred, unaccepted proposal.
- **Unaccepted proposal: replace shared array handles with move-owned arrays.**
  Assignment would transfer ownership rather than alias the array object; sharing
  would require explicit borrows, roughly like Rust's `Vec`/slice distinction.
  This could simplify parts of alias analysis, but would require move,
  use-after-move and reinitialization rules and would break existing programs
  relying on implicit array aliasing. Recommendation: keep shared handles under
  the current design. Borrowed views replace aliases used only to inspect a
  subsection; they do not replace growable array objects. Reconsider removing
  shared handles only if implicit array aliasing itself is reopened. This is not
  approved for implementation and does not change current semantics.
- Explicit `@move`, append capacity reuse, truncation, and broader capacity/API
  rework remain deferred; this plan does not approve them.
