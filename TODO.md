# TODO

## Production shared arrays; other optimizations deferred

Ordinary assignments, arguments, returns, control-flow results and captures share
stable one-word array object handles. Scalars/enums/ranges copy by value; strings
copy shared immutable descriptors; structs/unions copy inline and shallowly with
shared array fields. `=` rebinds only; element stores, `+=` and `@clear` mutate
the shared object. `+` creates a fresh outer object with shallow children.
Array defaults materialize separately per constructor. Only explicit `@clone`
detaches array storage; slices produce readonly borrowed `&[T]` views.

Whole-program static proof runs after all bodies, with source-qualified diagnostics.
Readonly value traversals protect source objects and reachable arrays; reference
iteration enforces access permissions and snapshots the evaluated array object.
Callbacks may rebind the original variable without redirecting borrowed elements.
Writers to cloned or unrelated arrays are allowed; true source writes reject.
Implicit formatting/equality/extrema hooks protect traversals too; nested unknown
hooks remain conservative. The large struct/union reference-callsite audit is
still pending, not completed by this migration.

The earlier last-use copy-elimination work is not the production ownership contract.
Explicit graph clones remain potentially expensive; repeated
append in map/filter can still be quadratic. Append allocates new backing inside
the same stable object; `@clear` retains capacity and drops removed managed children.
Capacity reuse/APIs, stack promotion, `Seq`, `@move`, truncation, mutable views
and escaping views remain deferred; COW is a deferred **unaccepted proposal**. No broader
optimization work is resumed. `defer` remains explicitly postponed.

Plain/generic acyclic struct array fields support reads, replacement, append and
supported indexed updates. Updates retain the evaluated object before index/RHS
effects rather than writing a detached snapshot back into the field. Existing
whole-record/record-element references support array-field replacement/append,
indexed writes/compounds and indexed child clear. `[]mut T` permits object mutation
through a readonly record reference; field replacement still requires a mutable
record reference. Struct field-path borrows retain whole-owner protection, not
disjoint-field loans. Nested
arrays retain layout/depth limits. Immutable captures copy values shallowly with
shared array handles; mutable captures share cells. See `tests/array-fields.nov`.

## Current delivered status

Production array capabilities use distinct `[]mut T` and `[]T` types, and
`BodyChecker` / `GenericFunctions` now support writable-to-readonly top-level
value weakening with exact child types. `Ir.array_readonly` is a zero-copy
conversion; surrounding ordinary transfers also share the array object. Reverse and
nested conversions and function-signature variance reject. Bare generic `T`
preserves the exact capability; a readonly `[]T` pattern accepts writable outer
handles. Array access is now enforced independently of binding mutability:
`[]mut T` permits element writes/append/clear even on immutable bindings and
parameters; `let mut` permits rebinding. Unannotated `let` arrays infer readonly,
`let mut` arrays infer writable without upgrading readonly sources. Fresh literals,
clones and concatenations accept writable context. Element loans use array access;
whole-handle loans use binding mutability. Runtime shared objects and production
alias-aware static safety are active. Library builders and regression fixtures use
writable buffers and explicit clones where independent working storage is needed.
`tests/array-capabilities.nov` / `zig build test-cli-array-capabilities` cover
readonly parameters, returns, `@as`, exact/pattern generics, invariant callbacks,
effect-free `@TypeOf`, direct bindings/expressions and nested constructor fields.
The gate runs actual Nov tests in default/debug/release plus semantic and emit-C
negative cases, including capability inference and mutation rejection.
Mixed-capability conditionals pass; shared alias visibility is active.

`@clone(value)` is delivered: exactly one ordinary operand,
evaluated once, recursively detaching arrays, struct fields and active union
payloads. Scalars/enums/ranges retain their values; strings share immutable bytes,
and closures share their existing environment. Explicit cloning preserves repeated
array aliases within the detached result using an operation-local memo, including
cross-capability handles and aggregate payloads; separate calls remain independent.
Forced-GC/sourcefree tests cover topology, scratch cleanup and memo/backing OOM.
Void is forwarded. References
reject with `unsupported_borrow`; use `@clone(p.*)`, including in generic code.
Unevaluated `@TypeOf` validates cloning without executing operand effects.
Expected `[]mut T` / `[]T` annotations can select a fresh top-level array clone's
capability, but nested child types are invariant. Coverage is in `tests/clone.nov`
and `zig build test-cli-clone` (default/debug/release, formatting, semantic checks,
C emission and rejection cases, including generic callbacks/type queries).
Stable one-word array headers, traced backing, fresh empty identities, getter-based
emission and object-keyed clone memos support active shared-array semantics.
Ordinary transfers preserve aliases; explicit cloning graph-copies arrays while
preserving internal alias topology, shared strings and closure environments.

Lexical shadowing selects the nearest local/parameter/loop/match binding and
restores outer user names on scope exit, including types and import namespaces.
Initializers resolve before their new binding; same-block duplicates, duplicate
parameters and reserved primitive names still reject. Unified type/value lookup
and existing reference/borrow restrictions remain enforced. See
`tests/shadowing.nov` and `zig build test-cli-shadowing`.

Trailing commas control vertical formatter layout for argument/parameter lists,
array literals, named/anonymous/positional struct constructors, union payloads,
and field-only struct/union/enum type constructors. Without a final comma,
separators stay inline regardless of source newlines or width; comments and
multiline children retain necessary breaks. Type containers with methods keep
member line breaks. Commas are preserved, not inserted or removed. Single union
payloads accept a final comma (`U.some[value,]`); ordinary index/slice commas
remain invalid. Final type-field commas are optional, but internal separators
remain required. Existing block width and short-function brace rules are unchanged.
See `zig build test-cli-constructor-layout` and the owning formatter/parser tests.

`std.fn.apply(value: T, transform: (T) -> U) -> U` and direct operator
callbacks are delivered as ordinary public Nov helpers: `add`, `sub`, `mul`,
`div`, `rem`, `bitAnd`, `bitOr`, `bitXor` have `(A, B) -> C` signatures;
`neg` and `bitNot` have `(T) -> U` signatures. `equal`, `notEqual`,
`lessThan`, `lessOrEqual`, `greaterThan`, `greaterOrEqual` take `(A, B)` and
return `bool`. Backtick generic variables are independent, preserving exact
builtin types and accessible public mixed nominal hooks/results, without
conversions. Numeric wrapping/division/IEEE rules, structural equality and
array/string addition remain the underlying operators' rules. Predicate negation
is now named `negate(predicate)`; arithmetic negation uses `neg(value)`. No shifts, new operators, builtins or bit-not hook are added.
Arguments evaluate eagerly once left-to-right; apply invokes its callback once,
including void/error results. Array results share handles through shallow aggregates,
closure copies share cells, and `@TypeOf` runs no effects or hooks.
See `lib/README.md`, `tests/fn.nov` (thirteen tests) and the curated
`examples/functions.nov` (stdlib apply, arithmetic and add fold callback).
Array operators retain owning-array semantics; readonly borrowed slices are described below.


Array slicing produces readonly borrowed `&[T]` views for all ordinary storable
element types, without allocating or copying elements. Views retain the source
header, offset and length. `@clone(view)` creates recursively detached owned
storage, preserving internal alias topology. String slicing is unchanged.
Bounds are exact native signed `int`; negatives are relative to length, omitted
start is 0 and omitted end is length. `..` is exclusive; `..=` normalizes an
explicit end, requires it below length, then adds 1. An omitted inclusive end
means through length. Require `0 <= first <= exclusive_end <= len` after
normalization, with no clamping. Adjacent reversed inclusive bounds can be empty;
empty `[..]` / `[..=]` work, but empty `[..=0]` panics. Runtime bounds failures
use `array slice out of bounds` in every mode. Known-data globals support slices,
with reached invalid bounds rejected at compile time.
The base handle precedes once-only start/end effects; bounds normalize afterward
and construction starts a whole-owner readonly loan. IR-derived liveness protects
aliases/subviews through last use, including calls and CFG slot overwrites. Source
rebinding does not redirect a view. Indexing, iteration/zip, `@len`, printing and
cloning work; readonly collection inputs borrow owned arrays without copying.
Views cannot be returned, captured, globally/aggregate-stored or passed through
C ABI signatures. View-valued if/match and loop break/else expressions now merge
exact view types while retaining possible source loans. CFG-edge liveness keeps
unchosen sibling arms independent. Mutable/escaping views, reference iteration
and view equality remain unsupported. Reference bases require
explicit `r.*` slicing; direct literal indexing/slicing works. `@TypeOf` is effect-free.
See `tests/array-views.nov`, `tests/array-slices.nov` and their CLI targets.

``std.array.reduce(items: &[`T], combine: (`T, `T) -> `T) -> Option(`T)`` is
implemented as ordinary Nov, without a compiler builtin. Empty input returns
`.none[]`; singleton input returns `.some[first]` with no callback. Otherwise the
first element seeds a stable left fold, calling `combine(accumulator, item)`
left-to-right exactly `n - 1` times. Exact element/callback types are required;
all ordinary storable types work without equality or ordering. Eager once-only
arguments retain the evaluated input handle before callback construction/effects.
Traversals protect source objects; cloned/unrelated writers are allowed. Array
results otherwise share handles, closure cells stay shared, panics propagate,
and `@TypeOf` has no effects. Its user-library implementation can now traverse
`items[1..]` after seeding; the existing reduce regression works with that sliced
implementation without copying its tail. See
`tests/array-reduce.nov` (five tests), `zig build test-cli-array-reduce`
(all modes, relocated stdlib, import aliases and negative check/emit-C fixtures),
and actual-stdlib source-free forced-GC O0/O3/runtime-OOM backend tests.
`partition` remains deferred; no optimization work is resumed.

``std.math.abs(value: `T) -> `T`` is delivered as ordinary generic Nov for
native `int`, `i8`/`i16`/`i32`/`i64` and `f32`/`f64`, with exact input/output
types. Numeric-zero context rejects nonnumeric/nominal types; existing unary
negation rejects unsigned integers. Zero normalizes to positive zero; negative
values negate and panic `absolute value overflow` if the wrapped result remains
negative, covering every signed minimum. NaN propagates and negative infinity
becomes positive infinity. Arguments evaluate eagerly once, aliases/callbacks
specialize normally, and `@TypeOf` executes no effects or panics. No new builtin,
reflection or optimization is introduced. See `tests/math-abs.nov` (four
tests), `zig build test-cli-math-abs` (all modes, relocated imports, check/emit-c
negatives and signed-minimum panics), and the actual-stdlib source-free O0/O3
backend test with allocations forced to fail, including overflow paths.

``std.math.clamp(value: `T, lower: `T, upper: `T) -> `T`` is delivered as ordinary
Nov with exact same-type arguments and accessible ordering. It validates
`lower <= upper` before comparing the value, panicking `invalid clamp bounds`
otherwise; then returns lower, upper, or the original value with inclusive bounds.
Builtin float `<=` rejects either NaN bound (IEEE); a NaN input survives valid
bounds, as does in-range signed zero. Nominal `<=` is `!(upper < lower)` and needs
no equality hook. Eager left-to-right arguments, shallow snapshots/results,
shared array handles/closure cells and effect-free queries retain ordinary semantics.
See `tests/math-clamp.nov` (six tests), `zig build test-cli-math-clamp`
(all three modes, relocated imports, negative fixtures and reversed/NaN panics),
and the actual-stdlib source-free forced-GC O0/O3 backend test. No new builtin
or optimization work is introduced.

`std.array.min(items: []T) -> Option(T)` and `std.array.max` are delivered as
ordinary Nov wrappers: empty input returns `.none[]`, otherwise
`.some[@min(items)]` / `.some[@max(items)]`. No new builtins or ordering rules:
even empty input requires ordered `T` (builtin integers/floats or accessible exact
nominal less-than hooks; no mixed-only/private imported hooks). Exact types,
first ties/NaNs/signed zero, eager input handles, shallow shared-array results,
shared callback cells and effect-free `@TypeOf` queries follow existing extrema
and value-copy semantics. See `tests/array-extrema.nov` (six tests),
`zig build test-cli-array-extrema` (semantic/emit-C rejection fixtures and relocated
installs included), and the actual-stdlib source-free forced-GC O0/O3 backend test.
No optimization work is resumed.

`@min` / `@max` accept one `[]T` or at least two exact `T` values, returning `T`.
Ordering uses builtin integers/floats or an accessible exact `(T,T)->bool`
`@[operator(.less_than)]` nominal hook, not mixed-only hooks. Eager left-to-right
snapshots precede comparisons; array input/results retain shared handles. Static
traversal checks reject true source writes, allow cloned/unrelated writers and
remain conservative for nested unknown hooks. Stable left folds retain first ties/signed zero, retain leading
NaN and ignore later NaNs. Empty typed arrays panic in every mode. Readonly
`@TypeOf` validates without effects; globals allow known data but reject reached
custom comparator calls. See `tests/extrema.nov` and `zig build test-cli-extrema`.

`@default(T)`, argument-free `@[default]`, and `std.mem.take` are delivered.
Builtin defaults are `false`, numeric zero, NUL rune, empty string, exact empty
arrays (no element-default requirement), and empty exclusive integer ranges
`0..0`. Struct fallback uses only existing declared field defaults: every field
must have one, with no zeroing or recursive defaulting of missing fields and no
expansion of field-default syntax. A nominal struct/enum/union may mark one
ordinary immutable non-generic method with a body and exact `() -> Owner`
signature; generic containers and concrete `@This()` owner aliases are allowed.
The factory overrides struct defaults and supplies enum/union defaults; variants
are never chosen implicitly. `void`, functions, references and metatypes have no
default. `std.Result` has no automatic default. `std.Option(T)` supplies public
`@[default]` `empty: () -> Self = .none[]`, without requiring a default for `T`.

Factory names are arbitrary. Duplicate factories/annotations, annotation arguments,
invalid placements/signatures and conflicts with test/noreturn/extern/export/
stringify/operator annotations reject even when unused. Cross-module factory
calls require `@[public]`; inaccessible selected factories diagnose without
struct fallback. Factories are ordinary calls and may allocate, mutate or panic.
Readonly `@TypeOf(@default(T))` validates availability, signature and visibility
without demanding the body, running effects or publishing specializations.
Globals may use compile-time-known builtin/declared struct data defaults, but any
reached custom factory call requires runtime initialization in `main` or a
function called from it, including Option's factory.

`std.mem.take(&value)` wraps ``replace(dst, @default(`T))``. It evaluates the
destination once and the default source before `replace` reads the old value or
stores the replacement. It returns the old value under ordinary shallow
value rules, not move semantics: arrays share handles, records copy inline,
and closures share captured cells. A factory panic precedes the store.
`tests/defaults.nov` contains seven tests covering builtin and declared defaults,
aliases/generic containers, custom factories, Option, managed-value sharing,
runtime effects, readonly queries, inferred generics and reference places.

Union match payload bindings use `.variant[name] => expression`, replacing the
removed `=> |name|` form. Bindings remain immutable, prong-local, by-value and
single-name; omit brackets to ignore a payload and for payloadless variants.
Nested/ref patterns and `_` payload bindings remain unsupported. Constructors
outside patterns still use `.variant[expression]`. Result/Option and regression tests
use the new syntax; this is a breaking syntax change without a compatibility alias.

Structural value equality and explicit nominal equality hooks are delivered.
Default `==` / `!=` require exact operand types; direct comparisons also support
exact mixed-type equality hooks. Arrays compare length then elements,
records compare fields, unions compare active tags and payloads, and enums compare
raw tags by default. Nominal structs/unions/enums require exact identity, including
generic arguments; anonymous records require the same exact structural type.
Recursive traversal uses nested hooks and short-circuits at the first difference.
Array membership uses the same equality but still requires the needle's exact
element type; mixed direct equality does not broaden membership. Same-type
structural equality remains unless an exact `(Self, Self)` hook replaces it;
unrelated mixed equality hooks do not block it. Floats retain IEEE semantics
(NaN unequal, signed zeroes equal), including inside aggregates. Functions/closures, references
and ranges have no default equality; enclosing nominal hooks can stop structural
traversal before noncomparable contents.

`@[operator(.equal)]` or a literal qualified canonical
`std.builtin.Operator.equal` selects an ordinary immutable non-generic nominal
method with a body and exact `(A, B) -> bool` signature. At least one parameter
must be the exact nominal owner type, including concrete generic arguments;
generic containers may use `@This()` methods. Within each owner, one hook per
operator and ordered underlying operand signature is allowed; stripping one
readonly `&` makes value/reference spellings duplicates, and return types cannot
distinguish them either. Methods need distinct names because ordinary function
names are not overloaded. Duplicate/malformed attributes and
test/noreturn/extern/export combinations reject.
Qualified arguments must resolve to the canonical builtin enum, not another enum
with a matching tag. Private visibility is honored; imported hooks require
`@[public]`. A matching private imported hook diagnoses rather than being ignored;
invalid concrete signatures and inaccessible matching nested hooks also diagnose
rather than falling back. `!=` negates equality; it has no separate hook.
Enum match patterns always use raw identity, bypassing hooks. `std.builtin.Operator` exposes exactly `equal`,
`less_than`, `add`, `sub`, `mul`, `div`, `rem`, `try`, `deref`, `deref_mut`, `index`,
`index_mut`, `neg`, `bit_and`, `bit_or`, `bit_xor`, `shl`, `shr`.

Mixed operand/result operator hooks are delivered for:
- `equal`, `less_than`: `(A, B) -> bool`;
- `add`, `sub`, `mul`, `div`, `rem`, `bit_and`, `bit_or`, `bit_xor`: `(A, B) -> R`;
- `neg`: `(Self) -> R`.

These hooks follow the same ordinary immutable non-generic method-with-body,
canonical-tag and public-visibility rules. At least one parameter is the exact
owning nominal struct/union/enum; the other binary parameter may differ. `R` may
be any ordinary non-reference return type, including `void`. Each parameter may
independently be a value or exact readonly reference. Operator syntax borrows
already-evaluated snapshots only for the call, including temporaries; source
references still require explicit `.*`. Mutable-reference parameters and reference
returns remain unsupported. Nested equality, membership and extrema support these
readonly/mixed comparators with existing alias/effect checks. Invalid concrete
signatures reject even when unused.

Both nominal operand owners are searched for exact ordered parameter matches.
A unique hook is selected; multiple matches diagnose ambiguity with no owner
preference. No implicit conversions are used. Untyped literals receive unique
hook parameter context where possible; expected return types never dispatch.

Only `less_than` is required: `a > b` is `less_than(b, a)`, `a <= b` is
`!less_than(b, a)`, and `a >= b` is `!less_than(a, b)`; no independent tags exist.
For mixed operands, `>` and `<=` look up the reversed `(B, A)` signature; `>=`
uses the normal `(A, B)` signature, negated. Source operands are still evaluated
and snapshotted once left to right before argument reversal.
This boolean-negation derivation is not floating-point partial-order semantics.
Hook authors are responsible for their order; there is no default structural
ordering. `+=`, `-=`, `*=`, `/=` and `%=` derive from the corresponding binary
hooks, with a result exactly matching the LHS type: `Vector *= float` may use
`mul(Vector, float) -> Vector`, while `mul(Vec, Vec) -> float` cannot implement
`Vec *= Vec`. Operands evaluate once, left to right; compound assignment preserves
the pre-RHS LHS value and target snapshots like builtins, and may overwrite an RHS
reassignment. Hooks are ordinary calls that may allocate, mutate or panic.
Readonly `@TypeOf` validates without running hooks or publishing specializations.
Direct mixed equality and exact-element-type membership follow the rules above.

`shl`, `shr`, `try`, `deref`, `deref_mut`, `index` and `index_mut` remain reserved
and unsupported as overloads; no shifts are implemented.
`tests/operators.nov` has nine tests covering a scalar `Number`, generic
containers, compound targets, evaluation/snapshots, and enum/union hooks.
`test-cli-operators` checks all three C modes, relocated stdlib imports and
semantic/emit-C rejection cases. See `tests/mixed-operators.nov` for mixed
operators.

`nov test --filter <text>` selects case-sensitive name substrings before semantic
checking, in source order. Unselected semantic demands are ignored; syntax/attribute
validation remains. `--timeout-ms <positive u32>` is an opt-in per-test execution
limit: kill/reap, report failure, continue; compilation/descendants are not bounded.
No timeout by default. See `test-cli-test-selection` and `src/TestRunner.zig`.

The immutable UTF-8 type is now `str`, replacing `string` without a built-in alias.
Annotations, generic arguments, stringify signatures and printed types use `str`.
The `std.string` namespace, literals and internal string/GC representation are
unchanged. See `zig build test-cli-str` for migration and legacy-name rejection tests.

`std.string.parseInt` / `parseUint` return ordinary `Result(int/uint, ParseIntError)`
for strict decimal ASCII input. Optional signed `+`/`-`, unsigned `+`, leading zeros;
no implicit trimming, prefixes/separators or Unicode digits. `.invalidInput` and
`.overflow` errors cover malformed/out-of-range values, including native minimum
and maximum boundaries. Single-pass allocation-free Nov implementation, no new
builtins or conversions. See `tests/integer-parsing.nov` (five tests) and
`test-cli-integer-parsing`; arbitrary widths/radices and float parsing remain future work.

Array `+` concatenation is implemented for exact matching element types, including
all ordinary storable elements, contextual empty literals, generic callbacks,
unevaluated `@TypeOf` and known-data global initializers. Operands evaluate once,
left to right; the result has a fresh outer object with shallow shared children.
Existing append runtime
allocates fresh backing; in-place capacity reuse remains deferred. See
`tests/array-concat.nov` and `test-cli-array-concat`.

Record fields now autodereference named references, including nested reads,
writes/compounds, callable fields and `@clear(p.items)`. Pointee mutability governs
writes; reference bindings need not be mutable. Explicit `.*` remains valid.
Queries validate without effects; bare-reference indexing/length/clear and general
field borrowing remain outside this convenience. See `tests/mutable-methods.nov`.

Array-valued struct defaults support `[]`, scalar-literal elements and nested
literal arrays with exact contextual types. Generic `values: []T = []` accepts
all ordinary storable `T`. Every construction creates independent recursive
backing; explicit overrides skip unused defaults. Imported/returned/global
records and unevaluated constructor type queries retain these rules. Defaults
remain data-only, not computed expressions or general aggregate constructors.
See `tests/array-defaults.nov` and `zig build test-cli-array-defaults`.

Iteration loops now accept `: continuation`, including arrays, strings, ranges,
zip and reference iteration. The unit-typed continuation can use current iteration
bindings, runs after normal body completion or body-side `continue`, and skips on
`break`/`return`. Continuing from the continuation advances once. Body locals stay
private, owner loans remain protected, and inclusive/open MAX boundaries remain
safe. Parser, formatting, generic inference, unevaluated type queries and lowering
share these rules. See `zig build test-cli-iteration-continuations`.

Step 3 complete: nominal methods accept exact `&Self` / `&mut Self` receivers.
Instance calls borrow supported existing local owners and array elements, or
forward a named reference receiver, including reference parameters. Mutable
receivers require mutable storage; readonly receivers also accept immutable local
owners. Method bodies use explicit `self.*`. Method lookup accepts both `p.method()`
and `p.*.method()`; fields and callable fields still require explicit dereferencing.
Nested field borrows, global/temporary receivers, readonly mutation, escaping
references and bound method values remain rejected. Static `Counter.add(&c, n)`
and by-value receiver snapshots remain unchanged. Callable fields keep precedence
and ordinary argument lists, with no implicit receiver.

Targets/indices evaluate once before explicit arguments, left to right. Receiver
loans protect storage throughout argument evaluation and the call; conflicting
reads/writes/aliases/invalidation reject. Later reference rebinding does not
redirect a pending call. Generic containers (`Self = @This()`), method-local
backtick inference and imported public methods preserve exact types and visibility.
Type queries check receiver places/mutability without runtime borrows, calls,
mutation or captures. See `tests/mutable-methods.nov` (nine tests), README.md
and lib/README.md. Library helper signatures are unchanged; no builder, array
clear/truncate, new defaults or performance work is introduced. Optimization
remains **PAUSED**.

Step 2 complete: `std.string.trim(text: str) -> str`,
`replace(text: str, pattern: str, replacement: str) -> str` and
`repeat(text: str, count: uint) -> str` are ordinary Nov functions.
`trim` shares the source slice owner and uses scalar-aware native `int` offsets
without casts. It removes exactly Unicode `White_Space` (U+0009–000D, U+0020,
U+0085, U+00A0, U+1680, U+2000–200A, U+2028, U+2029, U+202F, U+205F,
U+3000), not BOM, zero-width characters, NUL or combining marks. `replace`
reuses split/join for exact case-sensitive, non-overlapping left-to-right matches,
including NUL, without normalization; empty patterns preserve the input content,
including empty text. `repeat` uses
existing string concatenation; zero count/empty input returns `""`, and empty
text skips the loop even for maximum `uint`. All arguments remain eager, once,
left to right; no callbacks or compiler changes. Current concatenation can copy
quadratically; performance work remains **PAUSED**. See
`tests/string-transform.nov` (seven tests and exact stdout), README.md and
lib/README.md. Mutable receivers are delivered separately in step 3 above.

Step 1 complete: `std.array.sort(items: []T, less: (T, T) -> bool) -> []T`
is an ordinary Nov stable insertion sort returning an independent copy. Required
`less(a, b)` orders a before b (`a < b` ascending, `a > b` descending); ties
(false both ways) retain source order. All ordinary storable element families
work with suitable comparisons/keys. Empty/singleton inputs make no comparisons.
Worst-case O(n²) comparisons/shifts, plus explicit graph-clone costs; no builtins or
optimizations. An explicit clone supplies independent working storage with internal
alias topology preserved. Eager arguments, traversal protection, shared closure
environments and natural comparator failure/panic
propagation retain ordinary language semantics. See `tests/array-sort.nov`
(nine tests covering boundaries, duplicates/stability, storable types, recursive
copies, captures, comparison effects and source snapshots). No new string helpers
or mutable receivers are part of this step; performance work remains **PAUSED**.

`std.string.toBytes(str) -> []u8`, `fromBytes([]u8) ->
std.Result(str, std.string.Utf8Error)` and public `Utf8Error = enum {
invalidUtf8, }` are implemented. Both directions copy into independent storage;
strings retain immutable UTF-8 owners. Ordinary Nov validation rejects invalid
leads/continuations, overlong encodings, surrogates, out-of-range scalars and
truncation before calling `@stringFromBytes`; invalid input returns
`.err[.invalidUtf8]`. NUL and exact bytes survive without normalization. Low-level
`@stringToBytes` and `@stringFromBytes` copy; direct `@stringFromBytes` panics on
invalid UTF-8 in every mode. Allocation failure still panics normally. No general
casts, arbitrary comptime execution, builder or optimization is introduced. See
`tests/string-conversions.nov` (nine tests covering boundaries, invalid families,
copy isolation, source scope/GC churn, propagation, matching and first-class/type
queries), README.md and lib/README.md.

`std.string.join(parts: []str, separator: str) -> str` is implemented as
an ordinary Nov loop using existing string `+`. Empty parts arrays return `""`,
singletons preserve their content, and empty separators concatenate. Separators
appear only between parts, including empty parts. Exact UTF-8 bytes and embedded
NUL are preserved without normalization. Inputs remain unchanged and results
retain valid immutable content. See `tests/string-join.nov` (five tests).

`std.array.count(items: []T, predicate: (T) -> bool) -> uint` and
`findLastIndex(items: []T, predicate: (T) -> bool) -> std.Option(uint)` are
implemented as ordinary Nov helpers. Count visits every element exactly once in
source order and returns zero for empty input. Last-index search visits last-to-first,
stops immediately on a match and returns its original zero-based unsigned index,
not a reverse offset; empty/no-match inputs return none. Both require an exact
`(T) -> bool` predicate and support all storable types without equality or ordering.
Eager left-to-right arguments retain the input object before callback construction;
callbacks may rebind captured variables safely, but true traversal-source writes
reject. Cloned/unrelated writers are allowed. Array handles and closure cells
remain shared, and `@TypeOf` performs no argument/callback effects.
See `tests/array-count.nov` and `tests/array-find-last-index.nov` (four tests
each), covering boundaries, visitation, managed copies, storable families, captures,
aliases, inference and pure queries. No new builtin or optimization is introduced.

`std.array.findLast`, `take` and `drop` are implemented for all supported storable
element types. `findLast` evaluates predicates from the end, stopping immediately
at the first reverse-order match, and returns canonical `std.Option(T)` or none.
Empty input invokes no predicate. `take` keeps the first `min(count, len)` elements;
`drop` discards them. Counts are `uint`, clamped even at maximum `uint`; zero count
and empty input follow those rules. Results preserve source order and existing
fresh outer arrays with shallow shared children; closures still share environments.
Inputs are not mutated, and arguments remain eager and left-to-right. See
`tests/array-selection.nov` (eight tests). These helpers add no compiler
builtins, reverse iterator, borrowing, extra APIs or optimizations. Repeated string
concatenation/array append can be quadratic; performance work remains **PAUSED**.

`std.string.split(text, separator) -> []str` is implemented in Nov. Exact,
case-sensitive, non-overlapping Unicode-scalar separator matching preserves
leading/trailing/adjacent empty fields. Empty input with nonempty separator gives
one empty field; no match gives the whole input. Empty separator returns `[text]`,
including `[""]` for empty text. Arguments remain eager and left-to-right. Field contents are zero-copy
immutable views with retained owners; split allocates a fresh outer array.
Source-free generated-C tests check owner/data identity, forced-GC retention,
fresh split results and runtime OOM at O0/O3. Later array transfers share handles. No compiler semantics,
normalization or optimization changes were needed for split. See tests/string-split.nov (five tests).

Positional anonymous structs support zero-based `.0`, `.1`, etc. for reads,
exact-type writes through mutable owners, nested paths, callable fields and
explicit reference projections. Numeric selectors are compile-time canonical
decimal positions; invalid owners, huge selectors and out-of-range positions
produce compile errors. Ordinary floats/ranges remain intact and chained `.0.1`
is tokenized as two selectors. Generic inference and unevaluated type queries use
the existing structural field types. Arrays still use `[index]`; tuples do not
support bracket/dynamic indexing, field borrowing or destructuring. See
tests/positional-fields.nov (five tests).

Struct construction uses `Name.[field = value]` or contextual `.[field = value]`;
old `Name[...]` constructors are rejected outright. Same-name shorthand is bare:
`Name.[width, height]`, or `.[width, height]` with a named expected type. Without
named context, `.[x, y]` is positional; explicit named entries can mix with bare
shorthand, not positional expressions. Inferred `.[a = 1]` and `.[1, "a"]` create
canonical anonymous named/positional structs, distinct from nominal declarations.
Identity is ordered names/types (ordered types for positional values), independent
of values and source files. Contextual named construction maps source-order entries
into the expected layout; it is not conversion of an existing anonymous value.
Normal field storage, copies, captures, type queries and GC rules apply. Positional
access/destructuring and anonymous unions/enums are not introduced. See
tests/anonymous-structs.nov (five tests). Named debug output is unchanged.

Struct fields support all ordinary storable runtime types, including unions,
functions/closures and ranges. References, void/type/namespaces and unspecialized
generic templates remain non-storable, and recursive structural type graphs
remain rejected. Defaults support scalar and nested array literals; no deferred #
arguments or new compile-time/default evaluation is implemented. Direct callable
fields evaluate receiver/callee once before argument effects with no injected
receiver, taking precedence over method lookup. Noncallable fields do not fall
back to methods. Aliases, pipes, explicit dereferences, generic expected callbacks
and reference-parameter forwarding preserve ordinary call rules. Shallow copies
share active union array handles and closure environments/cells, and copy range
bounds/inclusivity; exact field replacement and supported nested paths work.
Formatting accepts direct function-type fields; default printability still requires
an enclosing hook for functions; ranges print their numeric bounds. See tests/storable-fields.nov (six tests).

Function/closure and range union payloads are supported, completing ordinary
storable value payload coverage. Callable copies share environments/captured cells;
range copies carry typed bounds/inclusivity without allocation. Match/.! extract
one layer before call/iteration. Existing @TypeOf can name a range type, and direct
inline range constructors are disambiguated from slicing using the variant base;
omitted endpoints remain invalid. Contextual generic function specialization,
container maps/chains/find, exact types, active roots/zeroed inactive slots and
copy behavior are covered. Functions remain unprintable unless an enclosing
stringify hook stops recursion; ranges print recursively. Direct struct fields now support those types;
reference payloads/escape, recursive layouts and structural signature cycles remain
unsupported. Function/reference edges do not consume inline-layout depth. See
tests/value-payloads.nov (six tests).

Direct nested union payloads are supported, including Option(Result(T,E)),
Result(Option(T),E), plain nested tags and std.array.find on union elements.
Existing exact nominal constructor/capture types and one-layer .! rules apply;
no automatic flattening, Option/Result conversion or nested pattern syntax.
Shallow active-payload copies share nested array handles; inactive by-value
fields are zeroed and inactive tags are not inspected. Nonallocating active-tag
validation precedes explicit cloning and formatting; value normalization preserves
source backing. Static GC descriptors retain the existing
zero-inactive-pointer-slot invariant in rooted backing (not arbitrary foreign
poisoned GC pointers). Default printing retains nested tags and user hooks.
Finite acyclic layout/depth rules remain; direct union struct fields work, while
reference payloads and recursive structural type/layout graphs are unsupported. See
tests/nested-unions.nov (six tests).

Direct array union payloads are implemented, including Option([]T), Result([]T,E),
array-valued errors and nested arrays. Arrays may contain any currently storable
element within finite acyclic layouts. Shallow shared-array transfers,
active-payload-only explicit cloning, zeroed inactive fields, precise managed-owner roots,
matching, .!, type queries, captures and structural printing apply. Immutable
strings share descriptors and closure elements share environments. One shared
IR payload gate enables the payload machinery.
Nested unions, functions/closures and ranges now work as payloads. Reference
payloads and recursive array-layout cycles remain unsupported. See tests/union-arrays.nov (six tests).

Expression-based @TypeOf queries are unevaluated and typechecked using frozen
lexical metadata. Normal numeric defaults and generic constraints apply without
runtime instructions, mutations, bounds/arithmetic checks, loans, captures, boxing,
specializations, converter execution or callee-body demands. Literals/interpolation,
match patterns/coverage, constructors, assignments, local declarations, parameter
scopes and reference uses retain ordinary static rules. Intermediate types are
validated even when absent from the final result. Readonly validation shares
ordinary checker rules and disposable IR pools; OOM tests verify no publication.
See tests/type-of-expressions.nov (five tests).

Stdlib `std.string` provides startsWith, endsWith, contains and find as ordinary
Nov functions. Searches are exact/case-sensitive Unicode scalar matches, including
NUL and immutable views; no normalization/grapheme matching. find returns first
zero-based scalar Option(uint), absence none; empty pattern matches zero and empty
prefix/suffix match. Arguments retain eager left-to-right evaluation and shared
immutable owners. Initial scalar indexing/slicing may rescan UTF-8; optimization
remains paused. No compiler feature, mutable-string or conversion API is added.
See tests/string-search.nov (five tests) and lib/README.md.

Option.andThen and Result.andThen chain container-returning callbacks without
nesting. They invoke next once for some/ok and propagate none/errors unchanged;
Result error types match exactly. Existing eager receiver/callback construction,
copy/capture and panic behavior apply. Both can return void success payloads;
Result can preserve void errors, while the callback input must be nonvoid. No
compiler or optimizer changes. tests/container-map.nov now has six tests,
including chained operations, static calls, skipped callbacks, eager construction,
void outputs and shallow record copies; CLI negatives enforce exact callback
container/error types and active callback panics propagate in every mode.

Stdlib container transformations are implemented as ordinary generic methods:
Option.map transforms some; Result.map transforms ok and mapErr transforms err.
Only the active matching variant invokes its callback, once; other payloads
propagate unchanged. Receiver snapshots precede eager callback construction.
Inferred closures, static/instance calls, canonical imported aliases, shared cells
and shallow inline record payloads with shared array fields retain current rules.
No error-catching or optimizer changes are introduced. Callback parameters and
mapped outputs must be nonvoid supported payload types. Result.map preserves void
errors via .!; mapErr cannot yet reconstruct a void success payload with existing
payload-expression syntax. Methods remain demand-specialized. See
tests/container-map.nov (five tests) and lib/README.md.

Cyclic source imports are supported, including self-imports, mutually importing
modules and the stdlib's `std -> array -> std` re-export graph. Canonical sources
are loaded once and backedges are retained without recursive rediscovery. Named
`std` and relative imports share identity when they resolve to the same file;
visibility and library-root lookup rules are unchanged. Actual circular value,
type-alias, generic-alias and by-value layout dependencies still diagnose.
Cross-source type aliases use one identity-keyed worklist and active global type
queries are bounded. Tests cover cycles, visibility, repeated lowering, canonical
Option identity, source-free emission and OOM. Zip body inference also correctly
distinguishes union constructors such as `.some[index]` from array indexing,
preserving unsigned payload types in `std.array.findIndex`.

Zip iteration is implemented: `loop item, index in items, 0.. { ... }` and
arbitrary positional arrays/strings/bounded ranges. Binding/source counts must
match; finite cardinalities must match before the first body execution, otherwise
all modes panic (no shortest-source truncation). Strings count Unicode scalars
with independent byte cursors. Inclusive/reversed/full-width ranges compare
exactly without count overflow. Open `start..` followers require a bounded source;
nonnegative literal starts default uint, negative starts int, typed starts retain
their type. Increment overflow only panics when another value is needed, including
on continue; completing at MAX is valid. Sources evaluate once left-to-right in
outer scope. Existing copy/capture/control/result and owner-loan contracts apply,
including disjoint-object reference pairs and alias/effect-aware later-source
checks; safe variable rebinding does not redirect reference sources. Open ranges remain loop-header-only. General iterators and stepped/
descending ranges remain deferred. See `tests/zip-iteration.nov` (six tests).

`std.array` now also provides `any`, `all`, `find`, `findIndex` and `each`.
Predicates short-circuit at the first decisive element in source order; empty
`any` is false and empty `all` is true. Searches return canonical `std.Option(T)`
and `std.Option(uint)` respectively, with a zero-based pointer-sized unsigned
index; absence yields none. `each` requires a void callback and constructs no
result array. Empty input invokes no callback, but argument expressions remain
eager and left-to-right. Existing shared-array/shallow-value capture contracts apply.
`find`, `findIndex` and the other helpers support all current array element types,
including nested arrays, unions, functions/closures and ranges. No new borrowing or optimization is introduced. See
`tests/array-search.nov` and `lib/README.md`.

Function expressions support inferred parameters and results: `(x) { x * 2 }`
works in `std.array.map([1, 2, 3], ...)`, with equivalent multi-parameter
`fold` and expected-function-type contexts. Braces remain mandatory and no `=`
appears before the body. Typed parameters, mixed signatures and explicit results
remain supported. Omitted expression results infer from final expressions and
returns; statement-ended/terminal-only bodies infer `void`. Declaration annotations
without a result still mean `void`. Immediately invoked closures and pipes combine
argument and expected-result constraints before numeric fallback. Inference queries
borrow lexical type metadata without creating capture environments or publishing
generic methods/specializations. Captures and reference parameters retain their
existing safety rules. Ambiguous standalone identity closures require annotations
or explicit backtick generics; recursive inferred results may need annotations.
Brace-free shorthand is deferred. See `tests/inferred-closures.nov`.

Floats are implemented in the core/source pipeline and C backend. The accepted
rules are `f32`/`f64`, with native `float` aliasing `f32` on 32-bit targets and
`f64` on 64-bit targets. Float literals use late context-first native `float`
fallback; integer literals may be checked directly in float contexts. Already
typed integers, `f32` and `f64` require exact matches: no implicit conversions or
numeric casts, and `@as` is only expected-type ascription.

Decimal/hexadecimal literals round directly to the target width, diagnose finite
overflow, and support underflow/subnormals and signed zero. Arrays, struct fields,
union payloads, function signatures, closures/generics, bounded `@TypeOf` and
scalar `@[extern]`/`@[export]` now support both widths (C `float`/`double`).
`+ - * /`, unary negation, `+= -= *= /=`, equality, ordering and array membership
use IEEE semantics. Division by zero yields infinity/NaN, not an integer panic;
NaN is unequal and unordered, while signed zeroes compare equal. `%`/`%=`,
bitwise operations, ranges and indices remain integer-only. Float match subjects,
`f16`, `f80`, `f128`, numeric casts and shortest-decimal formatting remain deferred.

Printing/interpolation and nested defaults use round-trip-safe `%.9g` for `f32`
and `%.17g` for `f64`, normalizing `nan`, `inf`, `-inf`, `-0`, not shortest output.
Generated C guards IEEE width/radix/subnormal support and `FLT_EVAL_METHOD == 0`,
rejects fast-math and disables FP contraction. Embedding assumes the C numeric
locale and normal round-to-nearest rounding. Float leaves add no GC roots;
shallow value transfers and stringify hooks remain unchanged. See README's
[float contract](README.md#floats) and `tests/floats.nov`.

Bounded `@TypeOf(x)` is implemented in `TypeResolver`, `BodyChecker` and
`GenericFunctions`. Exactly one operand may be a supported value expression,
including a runtime binding or imported value reference with visibility checks. Globals, visible locals/parameters, mutable/borrowed bindings and bindings
visible from enclosing closure scopes are queryable, including concrete
specialized function variables. Types/type aliases, namespaces and unspecialized
generic templates reject, even if a template has previously been specialized.
Calls, literals, arithmetic, fields, indexing, array/string slices, constructors, arrays,
blocks, conditions, matches, loops and inferable closures are supported without
execution. Queries validate operators, arguments, literal ranges, declarations,
match coverage, reference-use rules and intermediate constructed types.

Queries inspect canonical types without runtime evaluation, value reads, mutation,
runtime initializer dependencies, captures or mutable-capture boxing. They do not
relax existing scope, borrowing or global-initializer restrictions. Results work
in annotations (`[]@TypeOf(x)`), exact `@as(@TypeOf(x), value)`, generic type
arguments (`Box(@TypeOf(x))`) and module-level aliases
(`let Count = @TypeOf(global)`). Local type aliases and first-class runtime types
remain unsupported. Direct `@println(@TypeOf(x))` / `"{@TypeOf(x)}"` render
canonical static type names, without invoking the value's `@[stringify]` hook.
For local reference `p`, `@TypeOf(p)` returns its reference descriptor (`&T` or
`&mut T`), not the child value type; canonical output includes `&u8` / `&mut u8`.
`@TypeOf(p.*)` returns the pointee type without a runtime dereference; `@TypeOf(&x)`
inspects reference type metadata without creating a loan.
Function signatures can query earlier named parameters, including inferred generic
``(x: `T) -> @TypeOf(x)`` signatures sharing the parameter's constraints; integer
context/defaulting rules are unchanged. See README's [type-query contract](README.md#type-queries)
and `tests/type-of.nov` / `tests/type-of-expressions.nov`. Broader reflection
(`@typeInfo`, member enumeration) remains a proposal, not delivered functionality.

Integer literals now default to signed pointer-sized `int` only after contextual
inference in function bodies and global data initializers.
Annotations, call signatures, typed sibling operands/array elements/control branches,
and generic expected-result/body/argument constraints win before fallback. Bare
locals (`let n = 1`), negation, arithmetic, printing/interpolation
(`@println(1, "{2}")`), arrays (`[1, 2]` as `[]int`) and nested arrays infer;
empty arrays still need an element type. `id(1)` infers `int` without other
context, but a correlated typed sibling or expected result can infer `u8` first.
There is no implicit numeric widening or size-based fallback: values outside
native `int` bounds diagnose unless a fitting explicit type such as `u64`/`i128`
is supplied (128-bit backend limits remain). Float literals use their own late
native `float` fallback, never `int`. Direct nonnegative literal range bounds retain dedicated `uint`
defaulting; otherwise unconstrained numeric-expression bounds use `int`, with typed
bounds taking precedence. Globals now accept compile-time-known data, including
immutable value dependencies, supported constant operations and aggregates.
Literal negation may group its operand (`-{{1}}`); arbitrary runtime initialization
remains unsupported.

`std.array.map`, `filter` and `fold` are implemented in `lib/array.nov`,
publicly re-exported as the `std.array` namespace by
`lib/std.nov`. With `T`/`U` denoting inferred backtick variables, the APIs are
`map(items: []T, convert: (T) -> U) -> []U`,
`filter(items: []T, predicate: (T) -> bool) -> []T`, and
`fold(items: []T, initial: U, combine: (U, T) -> U) -> U`.
Map converts every element; filter preserves source order; fold is left-associative
from the seed. Callbacks run exactly once per element in source order and not at
all for empty input. Empty fold returns the seed. Callee and argument expressions
remain eager and left-to-right, even on empty input.
Ordinary functions, capturing closures and inferred generic closures/local generic
functions work within bounded inference; typed inputs/seeds supply exact constraints
before integer fallback, with remaining ambiguity diagnosed and no coercion. Ordinary
shared array handles remain intact through shallow structs/union payloads;
function/closure copies share environments and mutable cells. No aliasing pointer
mutation or error/panic catching is added; callback failures propagate normally.
`tests/array-helpers.nov` contains a runnable regression and six tests; see README
and `lib/README.md` for the `let array = std.array` alias and output. Native and
four-target release builds, helper CLI **66/66 steps**, focused non-storable-result
regressions, formatting and diff checks pass. Inferred []void and function void
parameters now diagnose before IR interning; arrays of void-returning functions
remain valid. Full Debug/ReleaseSafe suites were not rerun for this slice.

Generic closures and local generic functions are implemented. Both ``(value: `T) -> `T { ... }`` expressions and
local ``let identity: (value: `T) -> `T = { value }`` declarations support direct
inference, exact expected-function-type specialization and bidirectional generic
callback inference within the existing bounded solver. Latest focused closure
**32/32**, backtick **70/70**, and combined storable-array/generic-closure CLI
**59/59 steps** passed. Earlier full Debug units passed 989/990 with one skip;
subsequent review fixes passed focused regressions. Final full-suite attempts were
user-interrupted, not passes; user authorized committing before completing them.
Three tests previously over 20 seconds were split with all cases preserved into
20 tests; the longest measured split was 17.524 seconds. No tests were disabled.

Bounded named generic functions also support direct calls, contextual
specialization and generic instance-method inference. Historical parent validation
at **637114b**: native build, full Debug and ReleaseSafe
**1034/1034 steps** each (unit suite **958 passes / 1 existing skip**, 959 total),
Debug CLI **1019/1019 steps**, four-target release builds, formatting and diff
checks pass. Focused generic **55/55** and instance **32/32** tests pass.
The initial 400-second Debug timeout was investigated using per-test timing: the
full binary completed in 529 seconds, with no failures or infinite loop observed;
the normal build gate subsequently passed in about nine minutes under the approved
15-minute timeout. Most time is generated-C/allocation-budget testing; the slowest
test exercised 33 method/factory depth-boundary cases against concrete/generic
checking. Following the request to consider tests over 20 seconds, the parent is
splitting the three slow tests into smaller coverage-preserving cases, not
disabling them. This is test organization, not a new source optimization; current
timings and final gates remain pending. Broader performance work remains paused.
`PLAN2.md` is the current untracked handoff; `PLAN.md` is an unchanged archive.

Backtick inference combines typed runtime arguments, expected call results and
bounded body constraints before integer fallback, without implicit conversions. Nested
array/function signatures and nominal generic-container templates work, as do
canonical top-level/imported/public aliases and namespace/generic-container
static/sibling and instance calls. The concrete receiver container binds its type
parameters; method-local backtick variables infer from explicit arguments,
contextual generic callbacks, expected results and supported body constraints.
Static and instance forms share canonical specializations. By-value receivers are
exact nominal snapshots evaluated once before explicit arguments; reference
receivers use the step 3 call-scoped borrowing rules. Fields retain lookup precedence.
Ordinary closures inside generic bodies capture substituted concrete types;
local generic signatures can also introduce their own inferred variables.
Generic template captures happen once at creation: immutable values copy shallowly
with shared array handles and strings, while mutable cells are shared
across all specializations and copied specialized functions. Specialization and
copying never recapture. Runtime factory/loop evaluations have distinct
environments; escaping specialized values retain them and their contents through
GC. Borrowed captures and local recursion remain unsupported.
Typed bindings, `@as` and callback contexts can demand ordinary canonical function
references. Callback inference combines other arguments and expected results
bidirectionally, without duplicating runtime evaluation. Aliases, imports/public
reexports and static methods retain existing visibility rules. Runtime-polymorphic
unspecialized values and bound method values remain deferred; callable fields work. See
the bounded inference section below and README.md for the precise solver boundary.

Demand-driven canonical specialization is bounded to 64 expansion levels and
1024 specializations per defining module; inference has 8192-term/128-depth limits.
Unused generic bodies are not type-checked. Failed/OOM lowering rolls back partial
specializations/demands; speculative probes must not publish methods,
specializations, declaration IDs or body/worklist demands. Fresh nominal results
supply constraints without requiring prior instantiation. GenericFunctionTests has
been merged into `src/GenericFunctions.zig`. See the `Box.map` example in README.md;
`tests/generic-functions.nov` is being extended for generic methods. No new
regression-validation counts are claimed here.

Arrays now support all existing storable runtime types: bool, integer, rune,
string, enums, finite acyclic records, existing tagged unions, functions/closures,
nested arrays and integer ranges. `void` and compile-time `type` are not
storable; `f32`/`f64` are supported. Semantic integers extend through 128 bits;
reachable backend widths remain 8/16/32/64, including nested layouts and function
signatures. Range arrays can be annotated `[]..T`; integer fallback follows the
context-first rules above.
Nested arrays share object handles; tagged unions copy inline and shallowly,
sharing array handles in active payloads, including record fields. Existing
union payloads now include arrays, nested unions, functions/closures and ranges;
reference payloads remain unsupported. Function copies share existing environments/captured cells rather
than deep-cloning closures; immutable capture snapshots and mutable shared cells
retain their existing rules. Ranges copy bounds/inclusivity by value.

Comparable elements support recursive equality/membership, including enums,
unions, records and nested arrays, with exact nominal identity and recursive
`@[operator(.equal)]` hooks. Functions, references and ranges have no default
equality. Arrays now support
recursive printing/interpolation for printable elements; nested nominal values
use exact `@[stringify]` converters once in traversal order, overriding their value
and stopping structural recursion. Ranges print their exact numeric bounds.
Functions/closures have no default representation; aggregates containing them
need an enclosing valid hook that stops recursion. Malformed/inaccessible nested hooks reject.
Direct chained indexed/computed writes and `items[i].field` mutation remain
unsupported. Use a mutable element copy and assign it back, or existing scoped
stable-owner element loans for supported nested-array updates/replacement. No new
borrow forms or escaping references. Recursive layouts, including cycles through
arrays, and aggregate depth beyond 128 remain rejected.
See `tests/storable-arrays.nov`; its validation is historical, not a result
for the current generic-function work.
All optimization work stays paused; `defer` stays postponed. Namespace `use` syntax
is undecided; unfinished work is stashed, not implemented or approved for execution.

Constructor-field shorthand is delivered in `da7838c`: `Type.[width, height]`
reads ordinary same-name scoped values with the field's exact expected type.
It mixes with explicit fields in source order; omitted defaults follow supplied
fields. Imported types and generic aliases work. Unknown/out-of-scope names
reject even when a default exists; unknown/duplicate/missing/mistyped fields retain
normal diagnostics. Shared array-handle reads, borrowed-value reads and
closure capture rules are unchanged. Union/enum payload grammar is unchanged;
no new `use`/`pub` syntax is added. Contextual and anonymous structs are now
supported under the breaking constructor contract below.
See `tests/constructor-shorthand.nov` (five tests). Historical focused CLI
validation: **24/24 steps**; static review: no findings. These are not results for
the current generic-function work; its latest validation is recorded above.

Runes and Unicode scalar string inspection are implemented. `rune` is distinct from integers: `0..=0x10FFFF` excluding `0xD800..=0xDFFF`.
Single quotes hold exactly one scalar or escape (`'é'`, `'😀'`, `'\n'`, `'\xE9'`,
`'\u{1F600}'`); empty/multiple-scalar or invalid literals reject. Runes support
UTF-8 printing/interpolation via variables or inline rune literals, exact equality,
arrays, fields, literal matches with catchalls, union payloads and scoped borrows. No numeric conversions,
arithmetic, ordering, rune ranges or foreign ABI support.

String indexing decodes `rune` with native `int` scalar offsets; negatives count
scalars from the end. For a `str`, `@len(text)` returns the Unicode scalar count
as native `uint`, not the byte or grapheme count:
`@len("é😀\0") == 3`, `"é😀"[-1] == '😀'`, `@len("e\u{301}") == 2`.
Both indexing and length scan UTF-8 in O(n), allocating nothing; storage remains
UTF-8 bytes. See tests/runes.nov and tests/string-bytes.nov (historical name,
now a Unicode scalar example). String slicing is implemented: `text[start..end]`,
`text[..end]`, `text[start..]` and `text[..]`, with half-open `..` or inclusive `..=`.
Bounds are native `int` scalar offsets; negatives count from the scalar end.
An explicit inclusive end must name an existing scalar, then advances one boundary;
omitted ends mean through the string end for either operator. After conversion,
`0 <= start <= exclusive_end <= len` is required; invalid bounds panic in all modes.
Adjacent reversed inclusive bounds form an empty slice; an explicit end at `@len(text)`
or any explicit inclusive end on an empty string rejects. Base/start/end evaluate once,
left to right. Views are immutable, allocation-free and share the original GC owner
without copying UTF-8 bytes; small views retain the full allocation. `@len(text)` counts
Unicode scalars. Array slicing instead returns recursively independent copied
`[]T` values, not shared views. Array/string iteration is supported
as described below; see tests/string-slices.nov for slicing.

Language tests are executable: `@[test]` marks top-level `() -> void` functions,
excluded from normal semantic analysis/emission and not callable as ordinary values.
`nov test file.nov` selects only root-file tests in source order, compiles once and
runs each in a fresh subprocess, continuing after failures/crashes and reporting a
summary/nonzero failure status. No main required; supports --cc, --debug/--release
and --lib-dir. `@assert(bool[, str])` evaluates arguments eagerly once in order,
reports source locations, and remains active in all modes. No unwinding/recovery,
parallel execution, test filters, timeout flags or automatic dependency-test discovery.
See tests/tests.nov and README.

Explicit local references cover every supported non-void runtime value type:
bool, integers, floats, runes, strings, enums, structs/unions, arrays, ranges and
functions. Whole-local `let p = &a` infers `&mut T` iff binding `a` is mutable,
otherwise `&T` (readonly, not `&const T`); array-element loans instead follow
`[]mut T` versus `[]T` access. Readonly locals/parameters are borrowable. An explicit
`let p: &T = &mutableOwner` safely downgrades to readonly; an immutable owner cannot
provide `&mut T`. Binding `mut` is independent: `let p = &a` cannot rebind but
`p.* = value` works for a mutable pointee; `let mut p = &a` allows `p = &b` with
the same exact reference type, retaining any explicit readonly annotation.

Except for method lookup, pointee reads/writes use `.*`, including `p.* += value`,
`p.*[i]`, `p.*.field` and `p.*()`. `p = value` is not a pointee store. Reads such
as `let copy = p.*`, arguments/returns of `p.*` and `p.*.method()` retain ordinary
value-copy semantics, not reference escape. Bare reference copies (`let q = p`),
returning, storing in arrays/records/unions/constants, capturing and
reborrowing (`&p` / `&p.*`) are currently rejected. CFG reference rebinding is
implemented across `if`, `match`, short-circuit expressions, nested blocks and
loops, including conditions, continuation and exhaustion paths. The static proof
merges possible targets per CFG with slot kills and NLL snapshot liveness;
conflicting owner reads, writes or invalidation are blocked for any possible live
alias. Readonly loans remain exclusive. Newly borrowed owner storage must be in
the same or an outer lexical scope relative to the reference binding; an outer
reference cannot bind to an inner owner even if unused afterward. Conservative
owner-set frontend checks may overreject target-sensitive iteration.
`@TypeOf(p)` reports the reference descriptor with canonical names
such as `&u8` / `&mut u8`; `@TypeOf(p.*)` reports the pointee type without a runtime
read. See `tests/references.nov`,
`tests/reference-rebinding.nov`, `tests/reference-parameters.nov` and README's
delivered contract.

Reference parameter passing is delivered for functions, callbacks, closures,
inferred generic functions, methods and pipes. Use `f(p)`, `f(&local)` or
`f(&array[index])`; `f(p.*)` passes an ordinary child value instead. Mutable
arguments may weaken to readonly for the same child type, never the reverse;
this rule applies only to arguments, while function/callback types stay invariant.
Formal reference bindings cannot rebind, but mutable-pointee `.*` writes work.
Callees may forward reference parameters, not ordinarily copy/alias, capture,
reborrow, return or store them. Exact reference receivers now support bounded
instance borrowing and forwarding through either `p.method()` or `p.*.method()`.

Each reference argument snapshots its target before later argument effects:
`call(p, later)` still passes the old target if `later` rebinds `p` to `&b`.
Caller loans and managed-owner
roots span remaining argument evaluation and the entire call, including forwarding.
Multiple reference arguments must not possibly alias even when readonly:
`f(p, p)` / `f(&a, &a)` reject, as do unsafe later-argument owner changes. Array
loans remain whole-object, without element disjointness. Whole-program alias and
call-effect proof permits cloned/unrelated writers and rejects true source writes;
nested unknown hooks and unresolved effects remain conservative.

Runtime target loads capture the current handle before dereference RHS effects:
rebinding `p` to `b` inside `p.* += ...` still updates the old pointee. The captured
loan stays live through the final store. A new borrow of another element of the
same array still conflicts with a live compound's whole-owner loan; there is no
element disjointness. Ordinary rebinding after the last use works.

Local static array-element borrowing uses `let p = &localArray[index]` for all
supported elements, with whole-element and supported nested-record updates via
`p.*`. Static NLL/CFG fixed-point liveness ends the exclusive whole-array loan
after its last use, tracking branches, loop backedges, terminal controls and RHS
stores. Conflicting owner access diagnoses, including owner access during index
evaluation. Readonly loans remain exclusive. Index normalization/bounds happens
once; runtime handles lower to typed C pointers. Unit-typed IR
`reference_parameter` / `reference_argument` capabilities carry descriptors, not
ordinary first-class reference values. Internal Nov C prototypes use typed pointers,
but source `@[extern]` / `@[export]` reference parameters/results remain forbidden.
Stable owner roots retain managed backing for handles and captured target
snapshots. No runtime reference-validity checks or interior GC roots are
introduced; ordinary copies and pre-borrow snapshots share array handles,
with conflicting alias access checked statically. Nonlocal,
void and temporary sources, references to references and general pointers remain
unsupported. No manual memory management, pointer arithmetic, null references or
unsafe dereference is introduced.

Reusable range values are executable: start..end / start..=end construct integer
bounds once left-to-right, and loop i in range snapshots the source once per loop.
Reuse restarts at the beginning; source-binding replacement cannot affect an active
loop. Locals/copies/assignment and inferred branch/block/loop results work. Inclusive
state is per value, endpoint type exact; dedicated literal-bound int/uint rules,
empty reversed ranges and inclusive-MAX exhaustion remain unchanged. Otherwise
unconstrained numeric-expression bounds now use int after typed-bound inference. No allocation.
Arrays of ranges copy bounds/inclusivity by value. Source type `..T` requires
integer endpoints; `@TypeOf(@as(u8, 0)..1)` prints `..u8`, replacing `range(u8)`.
Aliases, ``..`T`` generic signatures, `[]..T`, references, fields and union payloads
follow existing storage rules; globals remain data-only. Only finite ranges are
values; open loop followers are unchanged. Default printing/interpolation uses
`start..end` or `start..=end` with exact signed/unsigned bounds, including extrema.
Array/record/union printing recurses and honors nested stringify hooks. No range
fields, equality/membership or general iterator protocol are introduced.
See tests/range-values.nov. Chained ranges diagnose; slice/match syntax preserved.

`lib/range.nov` exposes ``std.range.toArray(range: ..`T) -> []`T`` using an ordinary
loop and append with value copies. Empty/descending ranges yield empty arrays;
inclusive extremes retain existing overflow-safe iteration. See
`tests/range-types.nov` (five tests) for types, printing and materialization.

`@len` extends existing array/string support to finite bounded integer ranges,
returning native `uint` in O(1) without allocation or iteration. Reversed ranges
count 0; exclusive ranges count end-start, inclusive ranges add 1. Signed
cross-zero counts and full narrow domains are widened correctly (full inclusive
u8 counts 256). Counts exceeding native uint panic `range length overflow` in
all modes; compile-time-known global initializer overflow is a compile error.
Endpoints evaluate once left-to-right; stored/passed/returned ranges and generic
``length(x: `T) -> uint`` helpers work after instantiation. Type queries remain
unevaluated, synthetic `.len` stays removed, unbounded @len(0..) is rejected,
and reachable 128-bit backend widths remain unsupported. See
tests/range-length.nov and `zig build test-cli-range-length` (also part of
test-cli) for exact-output default/debug/release, imported folded globals,
native-width overflow boundaries and negative semantic/emit-c coverage.

Ordinary generic structs are executable alongside generic unions: named type
parameters, canonical declaration+argument identity through aliases/imports,
concrete fields/defaults, finite nested instances, direct Box(T).[...] constructors,
@This/Self and demand-specialized methods. They work in arrays and Option/Result
payloads with existing value-copy/GC rules. See tests/generic-structs.nov.
Array-valued fields share stable object handles, including concrete array
type arguments; contextual named constructors are supported. Value generics and
general comptime remain deferred.

Growable []str and acyclic nested-record arrays share stable objects at ordinary
value boundaries, with shared immutable string descriptors. Index values and replacements,
append, literal inference, copies/returns and managed owner tracing work. String
membership compares bytes, including UTF-8/NUL; record membership/equality now
uses recursive structural comparison or explicit nominal hooks. Indexed string
compounds remain unsupported. Owned expanded GC pointer maps cover
all managed capacity slots, with checked alignment/size/OOM and zeroed owners.
Nested/enum/union/function/closure and inferred range arrays now work under the
storable-array contract above; escaping element aliases remain unsupported. Record
elements may contain supported array fields with shared object handles.
See tests/managed-arrays.nov. Generic structs now work with supported field types.

Acyclic nested nominal struct fields and mutable-local nested field paths now work,
including aliases/imports/forward layouts and nested structs as union payloads.
Value copies have independent struct storage; immutable strings share backing.
Recursive layouts or depth over 128 aggregate levels diagnose; nested values must
be supplied explicitly unless covered by scalar/array literal defaults. C topological layouts
and recursively flattened string-owner roots preserve GC safety. Validation includes
late generic layouts, forged cycles, deep graphs and zero-root diamond performance.
See tests/nested-structs.nov and tests/storable-fields.nov. Array, union,
function/closure and range fields are supported.

Direct mutable-local struct fields support exact bool/integer/float/rune/string/enum assignment,
integer +=/-=/*=//=/%= and string +=. Compounds snapshot the old field before RHS;
final stores change only that field in the current local, preserving other-field
and whole-record RHS changes. Terminal RHS skips the pending operation/store.
Inline record copies remain separate but array fields share; strings share
immutable storage, and string owners stay
rooted. Bounded local element borrows also mutate fields; ordinary immutable
parameters and general temporary/pointer mutation remain unsupported. Exact
reference-receiver methods use the bounded step 3 borrowing rules.
See tests/struct-mutation.nov; generic structs now use the same mutation rules;
prioritized roadmap is in local untracked PLAN2.md; PLAN.md is archived.

Option.isSome/isNone and Result.isOk/isErr are ordinary public bool-returning
methods that test only the active variant, without unwrapping or inspecting payloads.
They work with scalar, record and void payloads. Real-import CLI tests cover both
tags, static/instance calls, method references, aliases and receiver effects.

lib/option.nov provides ordinary public Option(T), re-exported as std.Option, with
some payload/none variants, unwrapOr (eager fallback) and unwrapOrElse (zero-argument
callback invoked only for none). Real-import tests cover identity, exact types,
scalars/records/void, exhaustive matching, fallback effects and debug/release runs.
tests/options.nov demonstrates safe division and .! propagation from Option(uint)
to Option(str). Structural .! accepts exactly some/none with void none, yields
some or immediately returns enclosing none. Result behavior is unchanged; crossing
Option/Result families is rejected. Evaluation is once-only and later effects skip
on none; no builtin Option or implicit payload wrapping was introduced.

Ordinary generic union methods now specialize on demand by canonical concrete
container type, preserving aliases and independent type arguments. @This and
let Self=@This aliases work in signatures/bodies, as do static/instance calls,
callbacks, sibling/forward/recursive calls and exact concretized `@[stringify]`
conversion.
Unrequested signatures/bodies remain dormant; requested methods are fully checked.
This keeps void Result payloads usable without changing void-parameter restrictions.

lib/std.nov now publicly re-exports ordinary Result from lib/result.nov. Examples
use `let std=@import("std")` and `let Result=std.Result`; real-import CLI tests cover
its unwrapOr/unwrapOrElse methods and void payloads. Library lookup uses executable-
relative ../lib/nov or explicit --lib-dir, including relocated installs. Explicit
relative .nov imports resolve from the importer, cache canonical paths and reject
cycles. Namespaces do not inject bare names; aliases/re-exports preserve identities.

Separate AST owners, source-qualified spans/diagnostics, canonical declaration
identities, shared semantic/IR pools and defining-scope generic method resolution
now support multi-source compilation. Only root main is an entrypoint. Build output
cannot overwrite any loaded source, including imported library/symlink targets.
No source concatenation/name rewriting or builtin Result is used. Declarations and
nominal methods are file-private by default; both file and named imports require
explicit @[public] for cross-file access. Checks cover aliases/reexports, generic
instances and implicit `@[stringify]` calls. @[private] is unsupported. Runtime module
initialization, arbitrary package search and value generics/comptime remain deferred.

Instance calls value.method(args) work on nominal structs, unions and enums.
The explicit first parameter must match the exact nominal receiver type or an
exact readonly/mutable reference to it. By-value receivers snapshot once; reference
receivers select and protect their target once before explicit arguments, left to
right. Direct noreturn methods remain terminal. Fields retain lookup precedence.
Generic instance methods infer method-local backtick variables, sharing canonical
specializations with static/direct calls. Bound method references remain unsupported.
Callable fields use ordinary function calls, not method receiver insertion.
structured-errors.nov uses Entry.describe().

Nominal unnumbered enums are executable: qualified/contextual tags, aliases, exact
==/!=, exhaustive single-enum matches with qualified patterns/alternatives/catchall,
covered-pattern notes, literal globals, record fields and tag defaults, union
payloads, generic arguments and .! error propagation. Static methods/public and
default `Kind.tag` printing/interpolation and exact `@[stringify]` overrides at any depth
reuse container rules. Nested enum hooks run once per encountered value. Enum leaves add no GC
roots; internal uint32 ordinals expose no numeric/FFI policy. Numbered values,
backing types and numeric conversions/arithmetic/ordering remain unsupported.
Enum arrays support exact equality/membership. structured-errors.nov now handles
an enum .not_found kind.

Acyclic nominal records now work as ordinary/generic union payloads, retaining exact
identity through aliases, constructors, captures, copies and .! propagation. C
layouts are dependency-ordered and every nested string owner is rooted; inactive
payload fields are zeroed. Direct arrays and nested unions now work. Direct
function and range payloads now work; references and recursive layouts remain
unsupported. Reachable wide scalar leaves
still produce backend width diagnostics at the leaf field.

Printing and interpolation now support recursive named default formatting:
arrays `[a, b]`, structs `Entry[ name: Ada, scores: [1, 2, 3], color: Color.blue ]`,
empty structs `Empty[]`, scalar union payloads `Message.number[7]`, void alternatives
`Message.none`, and enums `Color.red`. Default record union payloads flatten to
`Message.entry[ name: Ada, scores: [1, 2, 3], color: Color.blue ]`, omitting the
payload's own type name. Strings/runes are raw UTF-8 without quoting or escaping;
this is debugging output, not source-roundtrip serialization.

Nominal values at every depth prefer an explicit container method marked
`@[stringify]` with exact signature `(SelfType) -> str` or `(&SelfType) -> str`, once per encountered
value in traversal order (array index order, struct declaration order, active union payload). A valid hook
replaces the value's representation and stops structural recursion, so unsupported
fields behind that hook are okay. A record payload's own hook overrides flattening:
`Message.entry[ <custom output> ]` (spaces around custom payload). Top-level hooks
run immediately after argument evaluation; nested hooks run during traversal and
can allocate/call user code with side effects. Malformed/inaccessible explicit
hooks reject even when nested; fallback is only for types with no hook.
No global overload lookup is added.

`@[stringify]` is argument-free and allowed once on an ordinary immutable method
with a body, with at most one marked method per struct/union/enum. The function
name is arbitrary; an unmarked `toString` remains an ordinary callable method and
has no effect on print/interpolation. Ordinary methods of generic containers are
allowed and must have the exact concrete `(SelfType) -> str` or `(&SelfType) -> str` signature; the
method's own generic function parameters are disallowed. Parameter names are
unrestricted, and exact type aliases are accepted. Top-level/local functions,
fields, mutable/bodyless declarations and aliases cannot be marked. It cannot
combine with `@[noreturn]`, `@[test]`, `@[export]` or `@[extern]`.
Cross-file conversion requires `@[public]` on the marked method, not just the
container, including through aliases/re-exports and for nested values. Diagnostics
now name `@[stringify]`: invalid annotation use and duplicate converters reject
at collection; inaccessible or non-exact converters reject when requested.
`tests/printing.nov` uses a marked `format` method, not a magic name, and covers
readonly-reference receivers, temporaries, nested values, generic containers,
conversion order and unevaluated queries. Readonly implicit receiver references
are call-scoped and cannot escape; `&mut SelfType` is not a valid signature.
Large formatters in the types example and aggregate regression fixtures now use
readonly references. Live view/traversal conflicts still reject through hooks.

Default printability is recursive: functions/closures, ranges and void values have
no default representation, including inside aggregates, unless a valid enclosing
hook stops recursion before them (void union alternatives are payloadless and okay). Unspecialized generics and namespaces are not runtime
printable; floats use the round-trip-safe formatting contract above. Bare integer
literals use ordinary context-first `int` fallback. Printing adds no builtin;
structural aggregate equality is delivered separately above.

Print-context compile-time types work in `@println(int, []int, MyType, (int)->bool)`
and interpolation such as `{int}`/`{MyType}`. They emit static name strings, not
runtime type values. Aliases display canonical unqualified names, native int/uint
display `iN`/`uN` at native width, and generic instances display `Box(bool)`.
Inline `[]int` in interpolation remains outside the existing parser grammar;
a type alias works.

After ordinary evaluation/shallow value transfers, default aggregate printing
streams without building a formatting string. Nested hooks may allocate and run
user code, but traversal protection rejects source writes, permits cloned/unrelated
writers and remains conservative for nested unknown hooks. Interpolation uses one-pass rooted string accumulation
and concatenations, not measurement plus one allocation; hooks execute once, not
once per pass. Outer chunk concatenations retain their existing costs. See `tests/printing.nov` and
`tests/structured-errors.nov` for printing and record success/error payloads,
propagation and captured error interpolation.

Terminal `@panic(message)` and function annotation `@[noreturn]` are executable.
`noreturn` is not a type: annotated functions return void, reject explicit returns
and possible normal completion. Direct annotated calls are terminal; ordinary
function values erase the guarantee and indirect calls conservatively complete.
Panic takes one exact string, evaluates once, attempts stdout flush, writes
length-based UTF-8 `panic: <bytes>\n` to stderr (including NUL), and exits 1 without
a backtrace. Branch/match merges and loop conditions track terminal paths; C emits
_Noreturn only on annotated functions, not function-pointer types.

Ordinary nominal tagged unions, exhaustive payload-capturing matches and bounded
ordinary generic union declarations are executable. `Result` is defined in Nov,
not a compiler builtin; see `tests/results.nov`. Explicit `U.ok[value]` and
contextual `.ok[value]` constructors preserve exact types. Payloadless variants
use `.none[]`. Copies preserve value semantics and share immutable string storage;
GC roots track zero-initialized payload owner fields. Single-union matches require
complete variant coverage or a catchall, with immutable private captures.

Plain named `type` parameters instantiate union templates, with canonical identity
by declaration and exact arguments. Template aliases and instantiated aliases work.
Expansion is bounded at 64 levels. Structural `.!` requires exactly `ok`/`err`
variants, evaluates once, yields success or constructs/returns the enclosing error
variant with identical error type. Ordinary returns never implicitly wrap payloads.
General comptime/value parameters, nested union/
array/function payloads and explicit tag enums remain deferred.
The filesystem error example remains design-only: filesystem APIs and file-resource
semantics are missing and intentionally deprioritized; imports are implemented.

Breaking struct constructors use `Name.[field = value]`, contextual
`.[field = value]`, and bare same-name shorthand `Name.[width]` /
`let p: Name = .[width]`. Inferred all-bare `.[x, y]` is positional; an explicit
assignment plus bare names is named. Contextual named entries map to the expected
layout regardless of source order; ordered identity applies to inferred shapes.
Old dotted shorthand `Name.[.width]` is rejected. Old
`Name[.field = value]` and `Name[]` are rejected. Anonymous named `.[a = 1]`
and positional `.[1, "a"]` values support storage, passing, printing and `@TypeOf`;
even homogeneous `.[1, 2]` is not an array. Structural identity uses ordered names
and canonical exact types across scopes/modules, and remains distinct from nominal
types. Named/positional mixing is rejected. Numbered `.0`/`.1` access is supported;
destructuring remains deferred.
Contextual named constructors retain scalar and array literal defaults. Anonymous
unions/enums remain deferred; union payloads, indexing and slicing are unchanged.
Nominal debug-print output remains `Name[ field: value ]` / `Empty[]`; anonymous
output is `.[ a: 1 ]` / `.[1, a]`. See `tests/anonymous-structs.nov` (five tests)
and `zig build test-cli-anonymous-structs`, included in the full CLI suite.

Bounded nominal value structs are executable; `tests/type.nov` is unchanged
and runs/checks/formats successfully. Separate declarations have distinct identities;
module aliases preserve identity. Flat bool/integer/rune/string/enum fields have exact types,
literal-only defaults and required-field diagnostics. Explicit `Type.[field=value]`
constructors evaluate supplied fields once left-to-right, then omitted literal defaults
in declaration order. Record value boundaries copy fields; strings share immutable
storage. Field reads work in interpolation. Container methods support scoped and
static `Type.method(...)` calls; direct print arguments with explicit
`@[stringify]` methods of exact signature `(MyType) -> str` or `(&MyType) -> str` call them once
immediately after evaluation, before the next argument. Without a hook, printable records use named default
structural formatting; nested fields/elements recursively invoke valid hooks once
in traversal order, stopping recursion at each override. Only
argument-free `@[public]` on immutable supported declarations is accepted;
declarations and methods are otherwise file-private under both import forms.
`@[private]` is unsupported. Explicit C export annotations are separate from Nov
visibility. C value layouts/root frames retain every string owner in
parameters, temporaries, local slots, global storage and control-flow merges.
Record globals support data-only initialization; container constants/types and
general C FFI layouts remain deferred. Nested structs, array fields and record
arrays are delivered under the shallow value-transfer rules above. See README's executable struct
contract; the older broader syntax examples below are not delivery claims.

Executable scalar status: integer binary `&`, `|`, `^` and unary `~` support
exact matching fixed-width 8/16/32/64 and native `int`/`uint` types, with same-width
two's-complement results, contextual literals before `int` fallback, no widening and no overflow
panic. Booleans use `and`/`or`; match-pattern `|` remains alternatives. Shifts,
bitwise compound assignments and computed match patterns remain unsupported.
See README's integer section for the executable contract; proposals below are
not an implementation checklist.

Immutable and mutable globals support all ordinary storable types: scalars,
strings, enums, structs, unions/Option/Result, arrays, concrete functions/closures
and ranges. Initializers are compile-time-known data only, including immutable
value dependencies, supported constant operations and aggregate construction.
Runtime/user calls and mutable-global reads in initializers are forbidden.
Compiler-generated startup allocation/copying of known aggregates is acceptable;
user runtime initialization belongs in `main`. Global void/reference storage and
borrowing globals (including imported globals and array elements) remain unsupported.

Globals remain file-private by default; `@[public]` mutable storage supports
qualified assignment/compound assignment and the existing field/array mutation
forms. Canonical imports share storage. Closures read globals live rather than
capturing snapshots; ordinary local copies retain value-copy semantics.
Literal inference, exact `@as` typing and backend integer-width restrictions are
unchanged; immutable scalar literals can still inline at use sites.
`tests/globals.nov` and `tests/globals-state.nov` demonstrate the contract.
`zig build test-cli-globals` checks exact run/test output in default/debug/release
modes, syntax/semantic checking, and rejection of runtime initialization,
mutable-global initializer reads, private/immutable writes and global borrows.

Explicit expression type context: `@as(T, value)` is implemented in function
bodies, including interpolation, and for supported global data initializers. It checks exact canonical types and contextual
literal bounds without a runtime conversion or additional array-copy boundary.
Numeric conversions, widening, signedness changes and general type values still
need language-design decisions; `@as` does not choose those semantics.

Canonical type aliases: plain immutable module `let Name = typeExpression` is
implemented for existing supported scalar, array and function types,
including nominal structs, forward chains and aliases in nested type components.
Aliases work in annotations and `@as`, never as runtime type values. Nominal struct
aliases additionally preserve explicit `Alias.[...]` constructors and static methods;
this does not introduce numeric constructors. Cycles have
source-related diagnostics; alias expansion is iterative and bounded to 128 active
expansions. Module-level `@TypeOf` aliases are supported as described above.
Local/mutable aliases, newtypes, general runtime type values, general generics and
comptime functions remain unsupported (bounded generic containers are delivered
above). Numeric conversion design
remains deferred; aliases do not add casts or alter the integer fallback rules.

Next step: add new IR that
- forward declaration
- resolve literals
- remaining operator overloads beyond the implemented equality, ordering,
  arithmetic, bitwise and negation subset
- have more usage safety than Ast
- start storing values in a constant pool

AstGen/Sema from zig looks to complex if we just want to generate some C code.
Move to a custom IR?

Figure out what (first) backend to chose
- **A language, probably C** ~but can be Zig or something else (JS)~
- A VM, a custom one (support JIT) or the JVM (or WASM)
- Native, either unoptimized for fun or dig into LLVM

Keep to the main features aka:
- functional: functions are first class citizen (?)
- async: good and lightweight async support is mandatory (no semantic yet)
- GC: nov should handle everything memory related
- interoperability with C unless it harms the features above
Keep Nov away from:
- Really low level stuff aka assembly, kernel or drivers. Use zig instead.

## Accepted reference roadmap (partially delivered)

- **Passing references: delivered** with call-scoped loans, target snapshots,
  forwarding and caller-held managed-owner roots under the rules above.
- **Returning and storing references: accepted, not implemented.** Ordinary
  reference copying/capture/reborrowing remain unimplemented too; parameter passing
  does not enable escape. This is an accepted direction, not merely a pointer proposal.
- **Reference returns are explicitly deferred at the user's request.** The escape
  lifetime policy is undecided: neither automatic GC promotion of escaping locals
  nor parameter-only reference returns is approved. Do not implement either rule
  or routinely reopen this decision until the user asks to resume it. Reference
  storage must not assume an unapproved escape policy either.
- Extend lifetime/referent tracking to returns and aggregate storage. Retain
  managed referents through GC for every live reference, including references
  stored in managed objects or returned beyond a callee's frame.
- Prevent invalidation statically or provide safe invalidation when owner storage
  is replaced, resized or outlived. Never expose dangling references or permit
  dereference of invalid storage. The present static NLL/CFG checks, bounds checks
  and rooted stable-owner model remain the baseline, not proof that escape is safe.
- This roadmap adds no manual memory management, pointer arithmetic, null or unsafe
  dereference. Broader raw-pointer/FFI/iterator proposals below are distinct and
  are not approved or implemented by this decision.

# Proposals and stuff to add

## Explicit member bindings and fallible main (not implemented)

Leading `use` syntax candidate:
```nov
let std = @import("std")
use std.{Option, Result}
```
This is explicit binding shorthand, not a new import mechanism: equivalent to
`let Option = std.Option` and `let Result = std.Result`. Preserve visibility and
lexical name rules; do not make bindings public implicitly. Initially limit it to
top-level namespace member bindings supported by ordinary declarations, not runtime
destructuring. No wildcard imports. Braces allow multiline lists; optional renaming
such as `Result as Outcome` is a syntax candidate, not a settled grammar. Public
re-exports remain a separate concern.

Separate entrypoint proposal:
```nov
let main: () -> Result(void, str) = {
    .err["error from main"]
}
```
Keep ordinary function-body `=` syntax. Returning `.ok[]` would exit 0; returning
`.err[message]` would print the message to stderr and exit 1. Recognition of Result
and exact error-output/flush details still need specification. Current executable
main remains `() -> void`; neither proposal changes the implementation roadmap yet.


## Agreed text-storage design (conversions delivered; builder future)

Keep one immutable, valid-UTF-8 `str` type. `let mut` permits rebinding and `+=`
creates a new string; it does not permit in-place byte changes. Use mutable `[]u8`
for unrestricted bytes. `std.string.toBytes` copies string bytes into independent
array storage; `std.string.fromBytes` fully validates UTF-8 and copies into an
immutable string, returning recoverable `Utf8Error.invalidUtf8` on invalid input.
These conversions are implemented; direct low-level `@stringFromBytes` instead
panics on invalid UTF-8.

A separate stdlib builder (tentatively `StringBuilder`) should preserve UTF-8 for
string/rune appends and require valid UTF-8 boundaries for text edits. Producing a
string initially makes an independent snapshot so later builder edits cannot change
it. Ownership-transfer optimizations, exact builder APIs and builder-specific
contracts remain deferred; bounded mutable method receivers are delivered.
Do not add a second built-in mutable-string type.

`rune`, scalar string indexing and half-open/inclusive scalar slicing are implemented (see
above). String views share the original GC owner without copying UTF-8 bytes;
small views retain the full allocation. Forward scalar string iteration is
implemented; grapheme operations remain deferred.

## Other proposals
- transform this file into GitHub issues
- commands:
  - no cmd: same as build
  - build: output a compiled file, 2 modes debug & release (ReleaseSafe)
  - run: execute a nov file
  - ~repl: run the repl~
  - test: run unit tests
  - fmt: format nov code
    - [x] in-place formatting and read-only --check for multiple files
    - [x] reject unsupported syntax without changing files; validate output preservation
    - expand beyond simple declarations, literals, operators, and comments
    - recursive directory traversal and stdin support
- strings:
  - [x] immutable UTF-8 literals, sharing, concatenation, `+=`, scalar length and output
  - [x] allocation-free, byte-exact `==`/`!=` (including NUL; no normalization)
  - [x] `{expression}` interpolation (including nested calls) for bool/fixed/native integers/runes/strings,
    recursive named arrays/structs/unions/enums with exact `@[stringify]` overrides at any depth
    and compile-time type-name strings; decimal boundaries, raw UTF-8/NUL output, rooted
    temporaries and formatter preservation
  - [x] quoted literals inside placeholders: `@println("{"a"}")`, `"{greet("Ada")}"`,
    `"{'é'}"` and nested interpolated strings such as `"{"hello {name}"}"`.
    Inner literals use ordinary escaped-quote/backslash/Unicode-escape syntax with
    no extra escaping layer. The shared scanner is bounded to 128 frames across
    strings, placeholders, runes and quoted identifiers; this does not enable
    otherwise unsupported quoted-name expressions. Raw source newline/NUL remains
    rejected; UTF-8 and NUL decoded from escapes are preserved in output.
  - each whole placeholder remains one bounded ordinary expression; outside literal
    tokens, blocks/control flow/comments/backslashes remain unsupported, as do
    formats/captures and global interpolation
  - proposal (not accepted or implemented): escape literal interpolation braces with
    `{{` → `{` and `}}` → `}`, instead of `\{` and `\}`; `"{{}}"` would produce `"{}"`.
    Current backslash escapes remain supported behavior; compatibility/deprecation
    rules are undecided.
  - [x] allocation-free O(n) scalar indexing returns exact rune, with int/negative indices and all-mode bounds panics
  - [x] allocation-free O(n) `@len(text)` returns native `uint` and counts Unicode scalars, not UTF-8 bytes or graphemes
  - [x] half-open/inclusive scalar slicing with native int/negative bounds, all-mode panics and allocation-free shared-owner views
  - [x] forward O(n) scalar string iteration (see Loop)
  - ordering, byte-buffer conversions and the UTF-8 builder remain deferred
- add tests, mainly for Parser, IRs, Codegen and Runtime
  - [x] initial parser, formatter, file-safety, and CLI regression coverage
- expand Render.zig to cover the full AST (simple declarations and expressions work)
  - based on std.zig.render from https://github.com/ziglang/zig/pull/21727
- Error type for each step (~Tokenizer, Parser~, IRs, Codegen, Runtime)
- handle SIG.INT correctly, need to write an alternative to isocline in zig
  - [zigline](https://github.com/alimpfard/zigline)?
- [x] render (parser) error with caret under the error + full line info
- add Timer for parsing_time, cod, 2 modes debug & release (ReleaseSafe)egen_time, runnning_time (or use tracy)
- implement correct leaking allocation to have fast exit time?
- add `let _ =` or `_ =` to discard the return value of an expression, it's mandatory to not ignore the returned value if it's != void
- extend operator overloading beyond the implemented subset (see Current delivered status):
  - exact operand types and defined hooks are required by the implemented subset
  - nominal `+` dispatches to the explicit `@[operator(.add)]` hook, not a method name
  - How to handle string * int?
    - use String.repeat() (how to make it comptime?)
  - Accepted numeric rule (implemented, not a proposal): typed operands must
    match exactly; no implicit int/float, signedness or float-width conversions.
    `1.0 + @as(float, 3)` supplies literal context, not a variable cast.
    Numeric casts remain deferred; `@as` does not convert typed values.
  - BigInt operations such as addScalar remain a separate future design.
- optimize tail call recursion
- tree shaking
- constant folding
- write nov website with nov as backend? idk
- add cache either in cwd or in $XDG_CACHE_HOME/nov/... (ofc finding the dir is
  handled by known-folders) like \_\_pycache__
- add a way to have better OOP, interface, traits etc idk I hate OOP but it
  sometimes stuff sucks without correct OOP
- add interfaces? (no)
- autodoc with doc comments `;;;`
- package system
- [compile time pseudo variables](https://docs.vlang.io/conditional-compilation.html#compile-time-pseudo-variables)?
  - like builtin module in zig
- formal grammar definition
  - https://craftinginterpreters.com/appendix-i.html
  - https://github.com/ziglang/zig-spec/blob/master/grammar/grammar.peg
  - https://doc.rust-lang.org/stable/reference/introduction.html
- IO API:
  - like zig: thin wrapper around read()/write() with optional buffering
  - same as C
  - buffering and async by default? (maybe customizable with compiler option)
- How to handle arithmetic overflow? current behaviour is to wrap,
  we don't want crash on arithmetic overflow
- add regex pattern as builtin type?
- [Switch Prongs Defined as Comptime-Known Arrays](https://github.com/ziglang/zig/issues/21507)
- dependant types?
- In std provide a simple way to create Struct of Arrays
  - `soa[.field][i]` and `soa[i]` with combining results
  - `&soa[i]` not possible
- Add in scope closure so `xxx.orelse(return 0)` could smh work?
- Look at [gleam](https://gleam.run) parser because they have no ; and cool expr
- Look at https://tour.gleam.run/data-types/bit-arrays/ idk if it's useful in Nov
- Proposal: `pub let` as shorter syntax for `@[public]` on declarations/methods.
  Keep private-by-default and identical file/named import visibility; this is syntax
  only, not implemented or approved as a replacement. Foreign symbol export remains
  a separate `@[export("symbol_name")]` annotation, not Nov import visibility.
- Proposal (not accepted or implemented): group annotations in one comma-separated
  block, e.g. `@[public, stringify]` instead of separate `@[public]` and
  `@[stringify]` blocks. Existing separate blocks remain the implemented syntax;
  argument-bearing annotations, mixing grouped/separate blocks, trailing commas,
  and duplicate/conflict rules still need specification.
- change attributes as a special anonymous struct?
  - from
```nov
@[public]
@[packed]
let myStruct = struct {}
```
  - to
```nov
@[ .visibility = .public, .layout = .packed ]
let myStruct = struct {}
```
- Support [APE](https://justine.lol/ape.html) & [Cosmopolitan](https://github.com/jart/cosmopolitan)? / Use it by default?
- Support casting? (check [this](https://c3-lang.org/language-rules/conversion/))
- type as values
- add `any` similar to zig's `anytype`
- assign destructure like zig
- Deferred, unaccepted array-view proposal: make views immutable or distinguish
  references from copies; delivered array slicing already returns copied `[]T` values.
- embed tcc into the compilator? (revive the repl proposal)
- arbitrary sized integers?
- support relative import e.g. `@import("github.com/nov-lang/idk_lib")`
- support circular imports
- variable number of parameters in a function?
  - implem `any` instead which works like zig's `anytype`
- support C variadic functions?
- add a way to convert a int to enum and enum to int.
- add a way to create an enum from a string.
- `opaque` container...
- add a [cons](https://en.wikipedia.org/wiki/Cons) operator instead of doing
  `+ [x]` to append a single element to an array?
- I think that we can actually allow parenthesis for grouping since function is
  now a type so it shouldn't make any issue in the parser
  - test this after implementing basic IR/CodeGen
  - note that this conflicts with one of the closure proposal
- Move `@print` etc... to stdlib? (either need to wrap args in an anonymous
  struct or allow to pass a variadic amount of parameters to a function).
- Make `*` always `*mut`? What are the positives and negatives of this change?
- Future format-option proposal (expression interpolation is implemented):
  `"{varname:[fill][alignment][width][.precision]:[custom options]}"`
  and use format like zig instead of the current `@[stringify]` converter?
- **Rework Parser to remove newline if they are unnecessary**
  - idk about render but this will simplify other steps a lot
- provide a way to duplicate a function based on parameters?
  - useful when an argument can be comptime or runtime (explicit `#` compile-time
    arguments are accepted but deferred; general `#` evaluation remains a proposal)
- Add `unroll` keyword to `match` and `for`, works like `inline` in zig
- Eliminate hidden pass-by-reference from the codebase, i.e. use \*const more ofth for params
- Make type optional (default to `any`) for function param?
- Remove c_int, c_long, ...  from language and add them to std.c smh instead.
- Cast with int(), u8(), etc...?
  - overloadable functions: `str()` and `len()`, also `next()`...

# proposal: add Traits or something similar

User-approved future direction (proposal only): compiler-recognized protocols may
be replaced or generalized with a Rust-like trait system for extensibility,
including **user-defined annotations**. No trait syntax or implementation has been
approved, and user-defined annotations do not work today. The ideas below remain
historical proposals, not accepted syntax or current functionality.

Historical proposals considered name-based overloading, such as `.toString()`
overriding the default format and `.next()` implementing an iterator. These are
not implemented name-based protocols: current printing requires explicit
`@[stringify]`; an unmarked `.toString()` has no special effect. `@len(value)`
accepts only arrays, strings and finite bounded integer ranges, not records or
user-defined length protocols.
A real record field named `len` remains ordinary field access.

I think it's a better idea to uniformize all of that with specific description
like traits which should make the language easier to understand and read.

Add a way to tell that a container implement a certain behavior, maybe
`@[impl(Iterator)]`, need a way to describe behavior.

https://github.com/ziglang/zig/issues/1268

# proposal: Annotations for container fields aka Tags
add [tags](https://github.com/Hejsil/zig-clap/issues/8#issuecomment-381637825)
to container fields, this is a must have (e.g. for arg parsing or json parsing)

this can allow to specify if a field is public/private or if it's constant/mutable
```nov
let User = struct {
    @[key]
    @[auto]
    id: Id,

    name: str,

    @[unique]
    email: str,

    todos: []Todo,

    moto: Option(str),
}

let Todo = struct {
    @[key]
    @[auto]
    id: Id,

    @[index]
    user_id: Id(User),

    @[relation(key = user_id, references = id)]
    user: User,

    title: str,
}
```

# Closures, anonymous functions & bind

Implemented: `(value: int) -> int { ... }` and `() { ... }` function expressions,
inferred function bindings, nonrecursive local definitions, higher-order calls and
escaping automatic captures. Immutable bindings/parameters snapshot by value
(shared array handles and immutable string descriptors); mutable bindings share GC-managed
cells. Function copies/arguments share environments, without recopying captures.
Transitive captures, generic methods, source-free IR and forced-GC/OOM paths have
regression coverage. Local generic expressions and typed local declarations now
follow the same capture rules: one creation-time snapshot/environment shared by
all specializations, with distinct environments for runtime factory/loop
instances. Specialized escaping values are retained by GC; unspecialized templates
are not first-class runtime values. See README and tests/closures.nov.
Final validation of the uncommitted generic-closure work remains pending.

Borrowed binding captures, recursive local definitions, inferred parameter/result
types, function fields and C callback ABI remain deferred. Calls
while a shared captured cell is borrowed are conservatively rejected, as are
calls during iteration over a captured mutable array (all call paths, checked
against final capture state, including captures discovered later); precise effect
analysis and concurrent shared-state rules remain future work.

Historical alternatives below are not executable contracts. Explicit C++-style
`[]` capture syntax was rejected: brackets remain construction syntax. Automatic
capture by binding mutability is the approved rule; `|x|` shorthand and bind
operators below remain unapproved proposals.

```nov
let forEach: (a: *mut []int, f: (int) -> int) = {
    for i in 0..@len(a) {
        a[i] = f(a[i])
    }
}
let a = [1, 2, 3]
; we need to specify the name of the argument but that's it (?)
; no need to specify the return type since it's inferred, no need for ->
; no need to specify the type of params sicne it's inferred
; body can be an expr since || delimit it
;
; so we have 2 types of functions, classic functions and instant function that
; needs to name its parameter but everything else is inferred from type,
forEach(a, |x| x + 1)

; similar to rust
let add = |a: int, b: int| -> int { a + b }
let add = |a, b| a + b

let x = [1, 2, 3].map(|x| x + 1).filter(|x| x % 2).sum()

; similar to c++
; []: capture list
; (): arguments
; {}: body
let add = [](a: int, b: int) { a + b }

; proposal: allow for below syntax so there is no difference between a function and a closure
; body block is necessary if we specify type
; pretty hard to parse if we accept grouped expr!
let add = (a: int, b: int) -> int { a + b }

; closure / anon/instant function
; proposal
let plusF: (x: *mut int, f: () -> int) = {
    x.* += f()
}
let n = 3
plusF(&n, () 3)
plusF(&n, () {
    let x = 120
    let y = 300
    return {x * x} / y - 3
})
; if f actually took an argument, f: (int) -> int
plusF(&n, (n) n)
plusF(&n, (n) {
    let x = 120
    let y = 300
    return {x * x} / y - n
})
; we can specify all infos like a function type
; body block is necessary if we specify type
plusF(&n, (n: int) -> void {n}

; or closure like
(arg) -> body

; bind
let x = Option.none[]
    >>= (arg) -> {body}
```

# Union
Problem: invalidating an interior pointer
```nov
@[public]
let main: () -> !void = {
    let Value = union {
        s: str,
        n: uint,
    }
    let mut value = Value.[ n = 42 ]
    let number = &value.n
    value = Value.[ s = "hello world" ]
    number.* -= 42
    ; outputs memory garbage
    @println(value.s)
    @println(number.*)
}
```
Solutions?:
- Disallow reassignment on union
  - In what situation is this an issue?
  - This means that we only need to alloc for the tag + size of the field we
    use instead of tag + max size of fields thus saving memory

# If
Add catch syntax for unions?
```nov
if expr |val| {
    ...
} else |err| {
    ...
}
```

# Arrays

Growable `[]T` value arrays now cover all existing storable runtime types under
the current delivered contract above, with
pointer-sized uint len/cap, native int negative indexing, shared one-word object
handles at value boundaries, literals (including context-typed empty arrays),
`@len(values)` element counts as native `uint`, mutable element replacement and
self-safe `+=` append and nonmutating `+` concatenation. Formatting now covers supported array annotations (including
nested arrays), literals, indexing, `@len(value)` calls and direct
indexed replacement and integer element `+=`, `-=`, `*=`, `/=`, `%=`, with
token/comment/AST preservation and first-pass idempotence. Integer element compounds
now execute using one pre-index array snapshot and one index evaluation, reading
the old element before the RHS and mutating the captured object afterwards;
rebinding the original local does not redirect the pending update. Plain replacement retains its final-update bounds check; compounds
check on the pre-RHS read. No new memory forms are introduced. See README's
executable subset for precise limits and evaluation order. The proposals below
remain proposals; array truncation APIs, length growth initialization,
final array views/redesign, general pointer elements
and capacity APIs are still deferred. Copied array slicing is delivered; the
final-view proposals remain unaccepted; shared handles are delivered. Safe reference passing is delivered alongside
local `&T` / `&mut T` references. Returning/storage remain accepted future work;
reference returns are explicitly postponed pending an escape-lifetime decision.
All further optimizations remain paused.

`value in array` membership is delivered for all comparable element types,
including scalars, enums, records, unions and nested arrays, using exact types
and recursive equality hooks. Bidirectional literal context precedes integer
fallback (`1 in [1, 2]` and `1 in []` use `int` elements). It returns bool,
evaluates left then right once, uses readonly RHS projection with required effect
snapshots, and stops at the first match. Structural scanning does not allocate,
but user equality hooks may allocate or have side effects. Formatter support is
syntactic only. Functions/closures, references and ranges have no default equality;
pointer elements, conversions and general iterator protocols remain unsupported.

Array access and binding mutability are independent: `[]T` is readonly through
that handle, while `[]mut T` permits element stores/append/clear even on `let`
bindings and parameters. `let mut` permits handle rebinding, not capability upgrades.
References to array handles use `&[]T` / `&mut []T` (or writable array types),
with `p.*[i]` access governed by array capability and handle rebinding by the loan;
see the delivered reference contract above. Older `*` / `*mut` sketches below
remain separate proposals, not current reference syntax.

Array length uses `@len(values)`, not a synthetic field or method.

TODO:
- keep arrays like that aka growable size list etc... or move to static array like zig?
  - probably continue like that because it's garbage collected and easier for programmer ig
- add a way to initialize the capacity of an array without adding any element
  - `let x = []int.initCapacity(50)` x is an array with len = 0 but with capacity = 50
  - use a builtin?
  - `let x: [50]int`
  - `let x = []int{0}.repeat(50)`
- add a way to repeat an array like a string, allow to use that as an initializer
  - `let x = [1].repeat(50)` x is an array of 50 int with value 1
  - `let x = [@as(uint, 1)].repeat(50)` x is an array of 50 uint with value 1
  - `let x: []uint = [1].repeat(50)` x is an array of 50 uint with value 1

Approved executable storage contracts supersede the earlier shared-layout proposal:
arrays share stable one-word objects owning backing and native `uint` len/cap; strings share
immutable UTF-8 byte backing and no exposed capacity; public `@len(text)` scans for the
native `uint` Unicode scalar count, not the internal byte length.
See README and src/runtime/README.md for the implemented root/ownership model.

See [1](https://docs.vlang.io/v-types.html#array-methods)
[2](https://docs.vlang.io/v-types.html#array-method-chaining)
[3](https://tour.gleam.run/standard-library/list-module/)

```
; experimentation
; [1,2,3].map(a => a + 1).filter(b => b != 3)
[1,2,3].map(|a| -> a + 1).filter(|b| -> b != 3)

; [1,2,3] >>= \a -> [a+1] >>= \b -> if b == 3 then [] else [b]
;
; do
;   a <- [1,2,3]
;   b <- [a+1]
;   if b == 3 then [] else [b]
[1,2,3] >>= |a| -> [a + 1] >>= |b| -> if b == 3 { [] } else { [b] }
```

# Higher-order functions

`std.array.map`, `std.array.filter`, seeded left-fold `std.array.fold` and
optional unseeded `std.array.reduce` are implemented as ordinary library functions;
see the current status above. The method-chain and lambda syntax below remains a
highly experimental proposal, not the executable helper API.
```nov
; Traditional imperative loop
let num_list = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
let mut result = 0
for i in 0..@len(num_list) {
    if num_list[i] % 2 == 0 {
        result += num_list[i] * 10
    }
}

; With Higher-order functions
let result = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
    .filter(|n| n % 2 == 0)
    .map(|a| a * 10)
    .reduce(|a, b| a + b)
```

# Slice

String slicing is implemented as immutable shared-owner views (see above).
Array slicing is implemented as fresh recursively copied `[]T` values, not views
or references; see the current delivered status and README's Slice section.

Deferred, unaccepted final-view redesign reference:
https://docs.vlang.io/v-types.html#array-slices

Unaccepted array proposal (not current semantics): slicing creates a ref by
default unless type attribute states otherwise?

# Map
TODO: https://docs.vlang.io/v-types.html#maps

This will probably be implemented in stdlib instead.

# Match
Delivered bounded executable slice: bool/integer/rune/string literal alternatives,
positional multi-subject patterns, `_` wildcards and first-match selection. A single
canonical bool subject (including aliases) needs coverage of true and false, not
necessarily a final catchall; `|` combines coverage and `_` is universal even in
alternatives. Completely covered boolean prongs diagnose; partial overlaps remain
allowed. Integer/rune/string/multi-subject matches still require a final catchall,
including full integer-domain enumerations. General finite-domain analysis remains
deferred. Unary function/print pipes are also executable; fibo.nov
runs unchanged. Match subjects evaluate once left-to-right; pipes evaluate as
callee-first unary calls. Exact branch types, private scopes and terminal paths
reuse typed branch IR. Captures/enums/complex patterns/full exhaustiveness,
range patterns remain deferred. Bounded range and array/string loops are
implemented separately (see Loop). Identifier interpolation works in branch results.
Proposals below are not a claim of executable support.

TODO: check https://docs.vlang.io/statements-&-expressions.html#match

TODO: check https://tour.gleam.run/everything/#flow-control-case-expressions
- rework how match work and remove catch syntax
  - add [Flow-sensitive typing](https://en.wikipedia.org/wiki/Flow-sensitive_typing)?
    that could solve the issue with `if`

Delivered syntax: match over multiple scalar values with identifier interpolation
(discard assignment in this historical example remains unsupported)
```nov
_ = match x % 3, x % 5 {
    0, 0 => "FizzBuzz"
    0, _ => "Fizz"
    _, 0 => "Buzz"
    _, _ => "{x}" ; use `_` instead of `_, _`?
}
```

proposal: match over array
proposal2: revert to using `,` to separate values and allow match over
arrays/tuples instead of match over multiple values (no, allow both)
```nov
_ = match [1, 2, 3] {
    [] => "Empty array"
    [1] => "Array of just 1"
    [4, ..] => "Array starting with 4"
    [_, _] => "Array of 2 elements"
    _ => "Some other array"
}
```

proposal: match over start/end of string
```nov
let getName: (s: str) -> str = {
    match s {
        ; "Foo".. => TODO idk
        ; .."Bar" => TODO idk
        ; Prefix/suffix payload binding syntax remains undecided.
        _ => "Unknown"
    }
}
```

# Loop
Approved and implemented: condition/unconditional loops support optional
`: continuation` clauses. Body-side `continue` runs the continuation; `continue`
in the condition or continuation reevaluates the condition directly. `break` and
`return` skip the continuation. Unconditional loops can yield `break value` with
an exact inferred/contextual result type. Conditional loops with `else` now yield
an exactly compatible break or exhaustion result with bidirectional inference.
`else` runs on condition false, including zero iterations, and is skipped by break
or return. It is outside the completed loop's control scope: its break/continue
target an outer loop or diagnose. Terminal exhaustion paths do not contribute a
merge value. Arrays share handles at value boundaries; strings share descriptors.
Conditional loops without `else` remain void and reject value breaks; unconditional `else` remains
rejected. Bounded ascending `loop i in start..end { ... }` and
`loop i in start..=end { ... }` are implemented with
once-only left-to-right endpoint snapshots, an immutable per-iteration index (or
`_` discard), exact known integer bound types and overflow-free iteration.
Inclusive iteration visits the endpoint once and exits before incrementing it,
including on `continue` at the maximum integer. Two untyped direct literal bounds
(including literal brace grouping/negation) retain their dedicated rule: native
`uint` when both are nonnegative (including zero), otherwise native `int`, with
checked native fits. Other unconstrained numeric-expression bounds now fall back
to `int`, as in `1 + 1..3`; existing typed bounds win first. Neither rule performs
constant folding or runtime signedness selection. Range loops
without `else` yield void and reject value breaks. Both range forms now support
`else` and exact contextual/bidirectional break/fallback results using the approved
generic loop semantics. Normal exhaustion (including empty/reversed ranges and
inclusive MAX completion/continue) runs fallback once; source break/return skip it.
The fallback is outside the completed loop's control scope and cannot see its
index; bounds retain the parent scope. Arrays share handles, strings share rooted
storage, and terminal fallback paths contribute no merge value. See
`tests/range-search.nov`. Explicit range continuations,
stored unbounded ranges, stepped/descending ranges, general iterators, reference
iteration over ranges and labels remain rejected. Zip and loop-only open range
followers are implemented under the contract above.
Reusable bounded range values are implemented (see above); ranges are not
membership containers. See README for syntax.

Array/string iteration is implemented:
`loop item in items` evaluates the iterable once. Array items are immutable
shallow values, including shared handles for array-valued items. The source object
is rooted and protected statically, including aliases and reachable arrays.
Whole-program proof runs after all bodies, including callback and implicit-hook
effects: actual source writes reject, cloned/unrelated writers are allowed,
and nested unknown hooks remain conservative. Computed/borrowed sources retain
once-only evaluation.
Strings yield scalar `rune` values using a forward
UTF-8 cursor, O(n) for the full traversal; rebinding the immutable string source
is safe and cannot change the captured traversal.

`loop &item in items` accepts only unborrowed local array owners. Its scoped,
nonescaping reference retains the evaluated object/index; `[]mut T` permits writes
and `[]T` permits only reads, independent of binding mutability. The exclusive
whole-object loan protects the source even for readonly iteration. A callback may
rebind the original variable safely without redirecting borrowed elements, but
may not write the borrowed object through an alias. No
reference iteration over strings, ranges, temporaries or references/reborrows.
Reference bindings have array-capability-derived `&T` / `&mut T` types; all element reads
and writes use `item.*` (for example `item.* += 1`). Bare `item` cannot be copied,
passed, returned, stored or captured. Explicit pointee reads copy values normally.
Both forms preserve exhaustion `else`
(including empty sources), exact valued-break/fallback typing and `continue`
advancement. Break/return skip `else`; without `else`, value breaks reject.
See tests/iteration.nov and tests/zip-iteration.nov. General
iterator protocols/library-container iteration remain deferred.
`tests/fibo.nov` (unchanged) and `tests/fizzbuzz.nov` now pass semantic and
format checks and execute in default/debug/release modes.

- loop over multiple values with iterators, how? they need to have the same length
- allow backward iteration, this means that indexes are int instead of uint?
  - what about backward iteration on arrays, etc...?
```nov
let arr = [0, 4, 5, 1]
for i in 3..=0 {
    @println(arr[i])
}
```
- allow type annotation? (use that instead of taking *mut/& of item?)
```nov
let arr = [1, 2, 3, 4]
for x: int in arr {
    @println(x)
}
```

## Iterators
Future proposals only: array/string/zip loops do not implement a general iterator
protocol.

- an iterator is any object with a public .next() method that returns an
  Option(T) e.g. `next: (*T) -> ?U` (yes)
  - need a `(*T) -> ?*mut U` (no, \*mut is included in U if needed)
  - It's fine to iterate on an array and an iterator at the same time. It will
    panic if the iterator is null when array still has elelemnts and when
    iterator is not null when array as no more elements.
- use &[] and [] operator overloading instead? (no, too complicated and doesn't work for e.g. tokenizer)
  - []: `(*T, int) -> U`
  - &[]: `(*T, int) -> *mut U`
  - this is better than .next() because we know the len and [] op overloading
    is a cool side effect, but a separate overloadable length protocol
    doesn't make much sense; `@len` accepts arrays, strings and finite integer ranges
- use async with yield for iterators

## Use after realloc / iterator invalidation
Current array iteration prevents source mutation/new conflicting loans statically;
reference iteration exclusively borrows the evaluated array object, not the current
variable binding. Callbacks may safely rebind that variable without redirecting
borrowed elements; true object writes still reject, while cloned/unrelated writers
are allowed. This does not approve the mutation-during-iteration examples below
or general iterator/invalidation APIs.

Historical proposal:
- make it work by definition for all primitives (i.e. everything but iterators)
- for iterator do it like rust aka force immutability and stuff to prevent this from happening
```zig
const std = @import("std");

pub fn main() !void {
    const init_queue = [5]usize{ 0, 1, 2, 3, 4 };
    var queue = try std.ArrayList(usize).initCapacity(std.heap.page_allocator, init_queue.len);
    defer queue.deinit();
    try queue.appendSlice(&init_queue);
    // var i: usize = 0;

    // works fine...
    // const len = queue.items.len;
    // while (i < len) : (i += 1) {
    //     const item = queue.items[i];
    //     try queue.append(item);
    // }

    // infinite loop (expected behavior)
    // while (i < queue.items.len) : (i += 1) {
    //     const item = queue.items[i];
    //     try queue.append(item);
    // }

    // segmentation fault
    // for (queue.items) |*item| {
    //     item.* += 1;
    //     try queue.append(item.*);
    // }
    std.debug.print("{any}\n", .{queue.items});
}
```

# Operator Overloading

Equality and derived `!=` remain unchanged. The in-progress implementation also
supports `less_than` (with derived `>`, `<=`, `>=`), arithmetic/bitwise hooks,
`neg`, and derived arithmetic compound assignment; see Current delivered status
and README's Value equality / Operator Overloading sections for exact contracts.
`shl`, `shr`, `try`, `deref`, `deref_mut`, `index` and `index_mut` remain reserved
and unsupported; no shifts are implemented. The following are future design
notes, not executable overloads:
- `>>=`: `(*T, (*T) -> U) -> U`
- `[]`: `(*T, int) -> U`
  - probably too complex since we should be able to overload it twice with `U` and `*mut U`
- `.?`: unwrap...

# C FFI

Implemented: `@[export]` (exact declaration name) and `@[export("symbol_name")]`
(exact explicit C symbol) on ordinary immutable top-level functions. Export is
independent of Nov `@[public]`. The scalar ABI admits bool, 8/16/32/64-bit integers,
native int/uint, `f32`/`f64` (including native `float`), and void results;
unsupported names/signatures and duplicate symbols
diagnose. `nov emit-c --library file.nov` emits a translation unit without a process
main. Separate-TU C callers are tested with -O0/-O3 and strict warnings/UBSan. See
README and tests/exports.nov for the supported contract.

Implemented: bodyless `@[extern]` / `@[extern("symbol_name")]` declarations call C
functions under the same scalar ABI. Extern does not imply public; compatible
aliases share a symbol and incompatible signatures/noreturn contracts diagnose.
Direct/indirect/libc/custom-provider calls and source-free IR/OOM are tested.
tests/extern.nov contains compile commands for its tests/extern.c provider.

Deferred: C-specific integer aliases, variadics, pointers, managed-value boundaries,
foreign callbacks, extra object/library driver flags, generated headers and library
packaging.
The broader examples below remain proposals:
```nov
@[extern("malloc")]
let c_malloc: (uint) -> voidptr

@[extern("malloc")]
let c_malloc: (uint) -> voidptr = {} ; error extern fn can't have a body

@[export("nov_add")]
let add: (a: c_int, b: c_int) -> c_int = a + b
```

# Concurrency
TODO: add async/await/yield

What we want:
- Green threads i.e. lightweight user space threads that can run on multiple Kernel threads
  - this is what go does

Notes from the ignorant:
- Fibers and Async/Await tend to always have function coloring but are lightweight.
- "Goroutines" do not have color but are harder to implement? and heavier because relying "mostly" on OS threads.
- Thread Pool are easy to implement but only use kernel thread and are not incorporated into the language.

## [Fibers](https://en.m.wikipedia.org/wiki/Fiber_(computer_science))
- wren [fibers](https://wren.io/concurrency.html)
- buzz [fibers](https://buzz-lang.dev/guide/fibers.html)
- https://medium.com/the-tech-collective/the-unbelievable-simplicity-of-fibers-3339097948c4
  - https://github.com/roscopeco/fiber-blog-example/tree/main
- zig async...
- https://ayazhafiz.com/articles/23/a-lambda-calculus-with-coroutines-and-heapless-closures

## "Goroutines"
- https://docs.vlang.io/concurrency.html
- go goroutines

## Thread Pool
- zig std.Thread.Pool

## Previous Syntax Proposal
```nov
; async func, can be run normally or asynchronous
; signature: `(int) -^ int -> void
let range: `(n: int) -^ int = {
    loop i in 0..n {
        yield i
    }
}
```

# Attributes
TODO add a good way to make code usable on multiple systems through attributes.

TODO: add an attribute for signal handler and add a way to pass parameters to it
via SA\_SIGINFO (see std.debug.attachSegfaultHandler) `@[signal_handler(signal, args)]`

# Inferred generic functions (bounded executable subset)

Named direct-call functions use backtick-prefixed signature variables, not an
extra explicit argument, angle-bracket list or `#`:

```nov
let first: (items: []`T) -> `T = items[0]
let add: (x: `a, y: `b) -> `c = x + y
let sum: uint = add(1, 2)
```

Same-named variables agree; distinct names are related by body/operator constraints.
Typed runtime arguments and expected call results provide exact constraints. For
current builtin `+`, both operands/result need the same supported integer type or
string, without conversion. Exact constraints win before fallback;
`let sum = add(1, 2)` otherwise infers `int`.

`GenericFunctions.Solver.expression` handles reads/typed globals, bool/string/rune
literals, boolean operations, exact arithmetic/bitwise/comparison relationships,
array indexing/literals and string indexing, known record fields and array/string
lengths, block bindings, if/else, conditional/unconditional loops, scoped returns
and breaks, `@as`, supported direct calls, concrete
function-value calls and ordinary closures using enclosing substituted types.
Integer literals contribute deferred `int` fallback candidates, applied only after
exact constraints; index operands add no inference constraints.
Normal specialized-body checking still enforces supported operations. This is not
a solver for arbitrary statements: needed constraints outside the subset diagnose
unsupported inference; otherwise resolved bodies undergo ordinary checking.

Exact concrete function-type contexts specialize named generic functions:

```nov
let identity: (x: `T) -> `T = x
let apply: (f: (`T) -> `U, x: `T) -> `U = f(x)
let callback: (uint) -> uint = identity
let cast = @as((uint) -> uint, identity)
let answer = apply(identity, @as(uint, 42))
let contextual: uint = apply(identity, 42)
```

Callback inference combines signature/body constraints, other arguments and the
expected result bidirectionally. It yields an ordinary function reference to a
demanded canonical specialization, with no duplicated runtime evaluation. Typed
assignments, results, branches and arrays also supply exact contexts. Aliases,
imports/public reexports and namespace/generic-container static and instance
methods obey existing visibility. The concrete receiver binds container `T`;
method-local `U` follows explicit arguments, contextual generic callbacks, expected
results and bounded body constraints. See README.md for `Box.map`. Static and
instance calls share canonical specializations, preserving field precedence and
exact by-value receiver snapshots before argument evaluation. Reference receivers
use the delivered call-scoped borrowing rules above.
`let callback = identity` remains ambiguous; `apply(identity, 42)` can resolve via
`int` fallback. Conflicts reject, with no implicit conversions.

Local generic expressions ``(value: `T) -> `T { ... }`` and typed local declarations
``let identity: (value: `T) -> `T = { value }`` support direct calls, concrete
expected-function-type specialization and contextual generic callbacks. Captures
happen once at creation, including for unused templates: shallow value snapshots
with shared arrays/strings, and mutable cells shared across specializations
and copied specialized values. Factory/loop evaluations create distinct
environments; GC retains escaped specialized values and transitive captures.
Existing inference limits, borrowing restrictions and exact-type rules still apply.

Still deferred: local recursion, runtime-polymorphic unspecialized generic function
values and bound method values. Callable struct fields are supported. Local template bindings must be
immutable; copying/passing/returning requires a concrete specialization context.
Module-scope inferred generic expressions remain rejected; named generic
declarations remain supported. No explicit function specialization syntax or
general comptime evaluation is delivered. Existing explicit container parameters
remain unchanged.
`#` explicit compile-time arguments are accepted separately from backtick inference;
implementation is explicitly deferred.
Terminal paths do not impose `void` merge constraints; bare return constrains its
own function result to void. Fresh nominal result layouts materialize without
publishing method demands during probes, so inference is independent of prior
instantiation order; probes publish no methods, specializations, declaration IDs
or body/worklist demands. Regression tests in `src/GenericFunctions.zig` and
`src/CEmitter.zig` cover local generic inference/rejections, creation-time capture,
specialization sharing, separate runtime instances, escaping GC retention,
source-free IR, forged environments and OOM rollback. These are inspected test
contracts, not a claim that current gates passed. Parent final gates remain
pending; validation at **637114b** above is historical, not validation of the
current uncommitted generic-closure implementation.

# Comptime

**Accepted design; implementation explicitly deferred by the user.** `#` denotes
explicit compile-time arguments, not inferred generic type variables. Parameter
examples currently use `name: #Type`; the alternative `#name: Type` spelling and
general evaluation rules remain unsettled. Type-producing declarations are
conceptually functions returning `type`; current generic container templates are
a restricted implementation of that model, not general compile-time execution.

Keep this user example as a required distinction:

```nov
; Invalid: default is runtime, but the field default must be compile-time.
let Box: (T: type, default: T) -> type = struct {
    value: T = default,
}
```

Returning `type` must not implicitly promote all value parameters to compile-time.
With an explicitly compile-time default, the intended future form can construct
the type and its field default (using the documented marker spelling):

```nov
; Accepted design only; implementation deferred.
let Box: (T: #type, default: #T) -> type = struct {
    value: T = default,
}
```

Type construction depends on both type and compile-time value arguments. Current
`(T: type)` support is unchanged; do not implement this until the user resumes it.
The accompanying compile-time variable/expression/block/assertion sketches remain
unaccepted proposals, not delivered behavior.

```nov
; PROPOSAL ONLY: comptime variable?
let mut x = #0 ; no
let mut x: #int = 0 ; probably the best, #int and #uint can be bigger than their runtime equivalent
let mut #x = 0
let #mut x = 0

; Alternative parameter placement proposal only; not accepted:
let ArrayList: (#T: type) -> type = { ... }
; instead of
let ArrayList: (T: #type) -> type = { ... }
```

# Notes
- shifting warning: `x >> y` (same for `<<`)
  - error if y is signed
  - warn if y >= @bitSizeOf(x): `x >> ${y} is the same as x >> ${y % @bitSizeOf(x)}`
- Remember to check [value.zig](https://github.com/nov-lang/nov/blob/d8cc0edc95c43461e37b48a72d1e02b2307d278c/src/vm/value.zig) for cool stuff
- Declarations in top level can't be `mut`
- Approved strings (implemented; supersedes earlier platform/termination/mutation proposals):
  - Immutable valid UTF-8 on every platform, including Windows; shared storage at
    assignment and call/return boundaries. `let mut` replaces the binding only.
  - Internal lengths measure UTF-8 bytes; embedded NUL is valid. Public `@len(text)` is
    native `uint` Unicode scalar count, scanned in O(n) without allocation.
  - Literals, `+`, printing, locals, parameters/returns, conditionals and explicitly
    typed immutable literal globals are supported. Concatenation uses rooted GC
    backing; literals use static read-only bytes with a null traced owner.
  - Expression interpolation supports bool, fixed/native decimal integers, runes,
    shared strings, recursive default arrays/structs/unions/enums,
    exact `@[stringify]` overrides at any depth and static compile-time type-name strings.
    Nested hooks run once in traversal order and stop recursion at that value. Raw UTF-8/NUL is
    preserved without quoting, escaping or normalization. Placeholders are
    evaluated left-to-right once, including nested calls and scalar expressions.
    Inline strings/runes, quoted call arguments and nested interpolated strings
    use ordinary inner literal syntax without another escaping layer. Shared
    scanning has a fixed 128-frame bound; raw source newline/NUL is still rejected,
    while escaped UTF-8/NUL output is preserved. Each whole placeholder must be
    one bounded ordinary expression: blocks/control flow/comments/backslashes
    outside literal tokens and formats/captures remain unsupported. `\{`/`\}`
    still escape literal braces; doubled-brace escaping is not approved or implemented.
    Global interpolation is nonliteral and rejected, not eagerly evaluated.
  - Scalar indexing returns rune without allocation; negative indices count scalars
    from the end. Half-open/inclusive scalar slicing returns allocation-free views with shared
    GC ownership and no byte copy; small views retain the full allocation. String
    arrays work with shared immutable backing. Iteration, grapheme operations and
    C-string conversion remain deferred. No terminator or compile-time concatenation promise.
- `void` is Nov's unit type (`()` in Rust and OCaml, `Nil` in Gleam)
  - `void` only value is `[]` (`{}` in zig)
- about variable initialization:
  - initialize to zero by default if there is no initializer
  - no initialization if there is no initializer
  - require an initializer (need `undefined` keyword?)
- since Nov has first-class functions, how can we return a function?
  - do just like zig aka comptime function generation is possible e.g. with a
    generic or by making a function with proposed explicit comptime parameters
    (not implemented) and returning it
  - put it on the stack/heap? need executable memory which is bad, also idk how gc will handle that
  - look at how ocaml or rust does it
- Proposal only, not implemented: comptime assertion like `let _ = #{}`?
- move generic to attributes? `@[generic(T)]`

# Stuff to check & links
- check https://docs.vlang.io/functions-2.html#anonymous-&-higher-order-functions + closures
- Check std.zig.AstGen, std.zig.Zir and zig/src/Sema.zig for IR
- Check zig/src/InternPool.zig for storing variables
- Check std.zig.start.callMainWithArgs
- Defunctionalization
  - 3591260.pdf
  - https://blog.sigplan.org/2019/12/30/defunctionalization-everybody-does-it-nobody-talks-about-it/
- about compiler codegen optimization https://github.com/vnmakarov/mir/blob/master/mir-gen.c#L26-L47
- following to @dupe/@clone https://jvns.ca/blog/2024/08/06/go-structs-copied-on-assignment/
- https://go.dev/blog/slices-intro
- Go design
  - [What are the NO's in GO design?](https://kuree.gitbooks.io/the-go-programming-language-report/content/32/text.html)
  - https://www.bluxte.net/musings/2018/04/10/go-good-bad-ugly/
- Check [SSA](https://en.wikipedia.org/wiki/Static_single-assignment_form) and
        [CPS](https://en.wikipedia.org/wiki/Continuation-passing_style)
- Build system / project configuration: https://c3-lang.org/build-your-project/project-config/
- [roc-lang](https://www.roc-lang.org/examples/FizzBuzz/README.html) function pipes usage (instead of monads)
- [ML functions](https://en.wikipedia.org/wiki/Standard_ML#Language)
- 14-Semantic-Analysis.pdf
- https://stackoverflow.com/questions/44965/what-is-a-monad
- https://en.wikipedia.org/wiki/Algebraic_data_type
- https://en.wikipedia.org/wiki/Coroutine
- https://doc.rust-lang.org/book/ch13-01-closures.html
- Result
  - https://docs.vlang.io/type-declarations.html#custom-error-types
  - https://docs.vlang.io/type-declarations.html#optionresult-types-and-error-handling
  - https://doc.rust-lang.org/std/result/index.html
  - https://doc.rust-lang.org/book/ch09-02-recoverable-errors-with-result.html
- Change Parser.parseExprPrecedence? https://www.scattered-thoughts.net/writing/better-operator-precedence/
- https://www.scattered-thoughts.net/writing/notes-on-compiler-irs/
- Builtins
  - https://docs.vlang.io/conditional-compilation.html
  - https://docs.python.org/3.12/library/functions.html
- https://en.wikipedia.org/wiki/Clean_(programming_language)#Examples
