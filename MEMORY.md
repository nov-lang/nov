# Memory and value semantics implementation plan

This records the approved direction, not the compiler's current behavior.
Arrays currently have implicit recursive-copy semantics; the shared-array and
capability model below still needs implementation.

## Approved value semantics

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

## Array capabilities and binding mutability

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

Add `@clone(value)`:

- Arrays get independent storage, recursively cloning their elements.
- Structs and unions recursively clone fields or the active payload.
- Scalars, enums, and ranges retain the same values.
- Strings may share immutable bytes; redundant byte allocation is unnecessary.
- Functions and closures retain their existing identity and shared environment;
  arbitrary captured state is not recursively duplicated.

The goal is applicability across value types. Reference handling still needs a
precise rule: cloning must not turn a borrow into ownership, extend its lifetime,
or duplicate exclusive mutable access. Do not invent that rule during coding.

Remove implicit recursive array copies from assignment, argument passing,
returns, captures, defaults, and aggregate construction. Audit existing last-use
copy elimination against the new semantics instead of retaining old copies.

## Static borrowing across aliases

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

Array slicing should produce a view, not an implicit recursive copy. Current
copying slices are not the approved final semantics.

Owned growable arrays and borrowed views must remain distinct. View type syntax,
escape/lifetime rules, and mutable-view construction still require a design
decision before implementation. Use `@clone` when an independent copy is wanted.

## Large structs and unions: migrate call sites

Keep structs and unions passed by value by default, but encourage explicit
references when copying their inline representation would be inefficient.

**Audit and update `lib/`, `examples/`, and `tests/` to pass large structs and
unions explicitly by reference**: use `&T` for readonly access and `&mut T` for
mutation. Update declarations, methods, callbacks, and their call sites together.
Keep intentional by-value tests to verify the language's value semantics.

Judge cost from the complete inline layout, including nested fields and payload
representation, not field count alone. Array/string handles do not imply copying
their entire backing storage. No fixed size threshold has been approved; use
clear cases and document the guidance without making semantics size-dependent.

## Implementation sequence

1. Add array capability syntax, AST/type representation, inference, weakening,
   generic compatibility, type printing, and diagnostics.
2. Introduce shared array objects; update IR, C emission, GC tracing, globals,
   indexing, concatenation, append, and clear.
3. Implement `@clone` and remove implicit recursive copying.
4. Extend borrow checking across shared-array aliases and function boundaries.
   Do not ship shared mutation without the corresponding safety checks.
5. Migrate stdlib, examples, tests, and documentation, including large
   struct/union reference parameters. Cover defaults, closures, generics, and
   effect-free `@TypeOf` queries.
6. Implement borrowed views once their remaining design questions are settled.

Validate alias visibility, rebinding, capability weakening, recursive clone
independence, borrow conflicts through hidden/nested aliases, GC rooting, and
consistent default/debug/release behavior. Replace tests asserting obsolete
implicit-copy semantics, while preserving explicit-clone independence coverage.

## Deferred work

- Prefer stack storage for nonescaping values where possible; broader escape
  analysis and stack promotion are deferred optimizations. Scalars and inline
  aggregates already need no intrinsic heap allocation. Placement must preserve
  alias identity, closure capture semantics, and reference lifetimes.
- Copy-on-write remains a deferred, unaccepted proposal.
- Explicit `@move`, append capacity reuse, truncation, and broader capacity/API
  rework remain deferred; this plan does not approve them.
