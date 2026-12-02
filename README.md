# Nov

Nov is a multi-paradigm ~functional~ programming language.

Nov [typing discipline](https://en.wikipedia.org/wiki/Type_system) is
[static](https://en.wikipedia.org/wiki/Static_typing),
[strong](https://en.wikipedia.org/wiki/Strong_and_weak_typing),
sound and
[manifest](https://en.wikipedia.org/wiki/Manifest_typing) with bidirectional inference.

Nov has automatic memory management via a minimal tracing GC.
<!-- https://github.com/ivmai/bdwgc -->
<!-- autofree? https://docs.vlang.io/memory-management.html -->

## Examples

The curated [`examples/`](examples/) programs introduce the executable language:

| Example | Focus |
| --- | --- |
| [`basics.nov`](examples/basics.nov) | Variables, control flow and printing |
| [`collections.nov`](examples/collections.nov) | Arrays and collection helpers |
| [`text.nov`](examples/text.nov) | Strings, Unicode and text helpers |
| [`types.nov`](examples/types.nov) | Structs, enums and unions |
| [`functions.nov`](examples/functions.nov) | Functions, closures and generics |
| [`errors.nov`](examples/errors.nov) | Result, Option and propagation |
| [`references.nov`](examples/references.nov) | Explicit references and borrowing |
| [`numbers.nov`](examples/numbers.nov) | Numeric types and math helpers |
| [`ffi.nov`](examples/ffi.nov) + [`ffi.c`](examples/ffi.c) | C interoperability |

Run a standalone example with `nov run examples/basics.nov` (after building,
use `zig-out/bin/nov`); the FFI example includes its own C build instructions.
[`examples/test.nov`](examples/test.nov) is a separate educational guide to
`@[test]` and `@assert`; run it with `nov test examples/test.nov`.

Actual language and standard-library conformance regressions live in
[`tests/`](tests/), not `examples/`. Run a test file with
`nov test tests/array-count.nov`; see [Testing Nov code](#testing-nov-code)
for filtering and timeout options.

## Building

Requires Zig 0.17.0.

Growable arrays use an internal libc-only nonmoving mark/sweep GC. The
runtime is emitted for managed values and closures; programs using only scalars
and ordinary functions retain scalar-only emission.
See the [runtime API and root discipline](src/runtime/README.md) for layout, C
boundary, OOM, testing, and unsupported-reference contracts. Array slicing returns
readonly borrowed views; general pointers and escaping views remain deferred.
Bounded explicit local references and array-element borrowing are supported below. Immutable UTF-8 strings are supported below.

```sh
zig build
zig build test
zig fmt --check src build.zig
```

Check syntax in one or more files with `zig build run -- check file.nov`.
Diagnostics include the filename, line, column, source line, and a caret. Invalid
input or unreadable files produce a nonzero exit status. Single-file programs can
be compiled and executed through the C11 backend. The new typed IR provides
owned, canonical type/constant storage and verification. Internal module passes
collect names and diagnose duplicate/unknown names and initializer dependency
cycles for a bounded expression subset (type aliases are not runtime initializers).
Internal annotation analysis resolves
explicit `bool`, `void`, fixed-width integer, `f32`/`f64`, native `int`/`uint`/`float` and function
types, and checks numeric and boolean literals against annotations. Bounded function-body checking binds
parameters and checks integer arithmetic, boolean expressions, comparisons and
calls against collected signatures, including recursive calls. Immutable and mutable
locals (explicitly typed or inferred from their initializer) and blocks
with final-expression results are supported in function bodies. Immutable module-level
[type aliases](#type-aliases) name existing canonical types. Unconstrained integer
literals default to signed pointer-sized `int` after contextual inference;
lexical shadowing is supported. Mutable globals support ordinary storable types. Direct range
literal bounds retain their dedicated native `uint`/`int` rule (see [Range](#range)).
Lowering produces typed operations with source spans, ordered operands/call
arguments, explicit returns, and structured regions for boolean `and`/`or`,
`if`/`else`, scalar `match`, and condition-based or unconditional loops with optional continuation
clauses, value-carrying breaks, and conditional/range-loop exhaustion (`else`) results.
Global initializers must be compile-time-known data; runtime calls and reads of
mutable globals are forbidden. Global `void` values remain unsupported. An internal C11 backend emits verified IR, including fixed-width
integer arithmetic and program entrypoint emission through `emit-c`.
`@print`/`@println` support booleans, runes, strings, inferred or explicitly typed integers
(including `int`/`uint`), `f32`/`f64`, and default structural formatting for printable arrays,
structs, unions and enums. Nominal values, including nested values, can override
the default with an exact container method marked `@[stringify]`. Print contexts
also accept compile-time type names as static strings, not runtime type values.
Plain `check` remains syntax-only.

Use `zig build run -- check --semantic file.nov` for the current bounded
semantic/lowering subset. It runs declaration collection, initializer dependency
analysis, annotation/literal and function-body checking, then typed lowering and
IR verification. Source errors and unsupported/deferred forms fail with source
diagnostics (including related notes where available); recovered syntax errors
stop semantic analysis. Immutable and mutable globals support ordinary storable
types with compile-time-known data initializers (see [Globals](#globals)).
Initializers may construct aggregates and use immutable data dependencies, but
cannot call user code or read mutable global storage.
Immutable module-level type aliases are also supported. Functions need supported signatures (explicit or inferable) and bounded
expression bodies (including forward/recursive calls, local declarations and
assignments, nested blocks, boolean short-circuiting, `if`/`else`, explicit returns,
bounded integer range loops, condition-based or unconditional loops with continuation clauses and unlabeled
`break`/`continue`, value-producing unconditional, conditional-with-`else`, or range-with-`else` loops,
and empty void bodies).
Bare integer globals default to `int` when no explicit type context is supplied.
Runtime global initialization, global references/borrows and global unit values
are rejected, along with the other unsupported forms listed above. This is not a backend compatibility check: it
does not emit C, validate C integer widths, require `main`, build, or execute a
program. Each input file is checked independently; any failed/unreadable input
makes the command fail, without modifying files.

Emit a single-file program as C11 with `zig build run -- emit-c file.nov`
(or `nov emit-c file.nov` after installation). C source goes to stdout; diagnostics
go to stderr with a nonzero exit status and no partial source on analysis or
emission failure. Exactly one input file is required; `--semantic` and `--check`
are not accepted. This command does not modify files, invoke a C compiler, or run
the program. Redirect stdout to a `.c` file if desired.

The current target is native: `int`/`uint` resolve using the pointer width of the
running Nov compiler (64 bits on a 64-bit target, 32 on a 32-bit target).
There is no Nov cross-compilation option. All emitted C, including library output,
contains a C11 `_Static_assert` that `sizeof(void *) * CHAR_BIT` matches that width.
Compile emitted C for the same pointer width; a mismatched C compiler target is
rejected rather than silently changing alias semantics. This guard applies even
to programs without aliases, keeping one native-target contract without carrying
source spelling through canonical IR.

Build or run a single-file program (after `zig build`, use `zig-out/bin/nov`):

```sh
nov file.nov                         # same as nov build file.nov
nov build file.nov                    # ./file (file.exe on Windows)
nov file.nov -o path/to/program       # --output is equivalent
nov run file.nov --debug              # -O0 -g
nov build file.nov --release          # -O3 (also the default)
nov file.nov --cc /path/to/cc

nov check --semantic examples/basics.nov examples/numbers.nov
nov fmt --check examples/basics.nov examples/numbers.nov
nov run examples/basics.nov
nov run examples/numbers.nov
```

Both examples also work with `--debug` and `--release`, and can be built with
`nov build examples/basics.nov` / `nov build examples/numbers.nov`.

`build` defaults to the input basename without its extension in the current
working directory. It atomically replaces the output only after successful
compilation and refuses an output path resolving to the input source. `run`
compiles a temporary executable, inherits stdin/stdout/stderr and the current
working directory, then returns the program's exit code. On POSIX, signal
termination is diagnosed and mapped to `128 + signal` (capped at 255). Program
arguments are not supported yet; extra positional arguments are rejected.
`--output` is build-only; `--cc`, `--debug`, and `--release` are build/run-only.
The two mode flags are mutually exclusive. Neither command accepts `--semantic`
or `--check`. Omitting the command accepts all build options: the first positional
argument must end in `.nov` or contain a path separator (`/` or `\`); bare unknown
words remain command errors. Use an explicit path (such as `./source`) or `build`
for a source filename without the `.nov` extension.

Compiler discovery tries `--cc`, nonempty `NOV_CC`, nonempty `CC`, `cc`, then
`zig cc` if `zig` is on PATH. Each configured value is **one executable name or
path**, including paths containing spaces, not shell fragments or flag lists:
`CC='cc -g'` and `--cc 'zig cc'` do not mean multiple arguments. Use an executable
wrapper for extra compiler options, or put `zig` on PATH for the `zig cc` fallback.
Missing executables advance to the next candidate, including missing explicit or
environment selections. An executable that cannot start for another reason, or
starts and fails, stops discovery and fails the command. Empty environment values
are ignored; an empty `--cc` is an error. Every invocation uses `-std=c11`;
default/release builds add `-O3`, while debug builds add `-O0 -g`. These select C
optimization/debug information only, not different Nov semantics: wrapping
arithmetic, panic checks, output, and exit behavior stay identical in both modes.
No shell is involved. Compiler diagnostics (including compiler stdout) go to
stderr; compiler failure exits nonzero without running the program. If nothing
is found, the diagnostic lists candidates tried and suggests `nov emit-c`.

Generated C and executables are kept in a private temporary directory under
`TMPDIR`, then `TEMP`, then `/tmp` (current directory on Windows without either
variable), and removed after success, compiler failure, or normal child exit.
As with most temporary files, force-killing Nov or losing power may leave them
behind. `run` does not leave a build output in the current directory.

Programs require a root function named `main` with exactly type `() -> void`:

```nov
let helper: () -> void = {}
let main: () -> void = helper()
```

The C wrapper exits 0 when Nov `main` returns and the final stdout flush succeeds;
arithmetic and stdout failures panic with exit status 1. A panic first attempts to
flush stdout, then writes `panic: <message>\n` to stderr (no backtrace yet).
`nov emit-c --library file.nov` emits library C11 without a process `main` and does
not require a Nov entrypoint. Plain `emit-c`, build and run still require the root
entrypoint above. The library mode accepts `--lib-dir` but is not a shared-library
builder; compile/link the emitted C with your chosen C toolchain. Internally,
`CEmitter.emit` emits the library and `CEmitter.emitProgram` adds the wrapper.
Backend integer widths are restricted to 8, 16, 32 and 64 bits, including nested
function signatures, with source diagnostics for unsupported widths.

`@print` and `@println` return `void` and write arguments to buffered stdout,
separated by one space. Booleans use `true`/`false`; integers use decimal notation;
runes encode their scalar as UTF-8, including NUL.
`@println` appends a newline, including when called without arguments; `@print()`
outputs nothing. Arguments are evaluated left to right before the builtin writes
any output. Each stdout write and the program's final flush are checked; failure
panics with `panic: stdout write failed`. Runtime helpers are libc-only, `static`,
and emitted only when used. Library emission has no exit wrapper: the embedding
caller is responsible for its final stdout flush.

```nov
let number: i64 = -42
let answer: () -> i64 = number
let main: () -> void = @println(true, answer())
```

This outputs `true -42` followed by a newline. Bare integer literals such as
`@println(42)` default to signed pointer-sized `int`. Explicit annotations, `@as`,
call signatures and typed sibling expressions take precedence over that fallback.
Interpolated strings can be printed like any string. Ranges print as `start..end`
or `start..=end` with exact signed/unsigned numeric bounds. Functions/closures
and void values have no default representation; aggregates containing them also
reject unless a valid enclosing hook overrides that value and stops structural
recursion. A void union alternative is payloadless and printable. Unspecialized generic templates and namespaces are not
runtime printable. Float leaves use the [float formatting contract](#floats). The C
backend continues to reject integer widths other than 8/16/32/64.

Default formatting recurses through nested aggregates:

| Value | Representation |
| --- | --- |
| Array | `[a, b]` (empty: `[]`) |
| Struct | `Entry[ name: Ada, scores: [1, 2, 3], color: Color.blue ]` |
| Empty struct | `Empty[]` |
| Union with record payload | `Message.entry[ name: Ada, scores: [1, 2, 3], color: Color.blue ]` |
| Union with scalar payload | `Message.number[7]` |
| Void union alternative | `Message.none` |
| Enum | `Color.red` |

Strings and runes are raw UTF-8, without quotes or escaping, even when nested.
This is debugging output, not an unambiguous source-roundtrip format. Every nominal
value, including nested fields, elements and union payloads, prefers its explicit
`@[stringify]` converter with exact signature `(SelfType) -> str` or
`(&SelfType) -> str`. Each
encountered hook runs exactly once in traversal order: array index order, struct
declaration order, and the active union payload. A valid
hook replaces that value's entire representation and stops structural recursion,
so unsupported fields behind it do not prevent printing. Malformed or inaccessible
explicit hooks reject even when nested; only the absence of a hook enables the
default. A default record payload is flattened into the union's brackets, omitting
its own type name. If that payload has a hook, its output replaces the fields:
`Message.entry[ <custom output> ]` (with spaces around the custom payload).

After ordinary argument evaluation and shallow value transfers, direct default
aggregate printing streams without building a formatting string. Nested hooks may
allocate and call user code, but static traversal loans protect source arrays:
true source writes reject, cloned/unrelated writers are allowed, and nested
unknown hooks remain conservative. Interpolation converts aggregates in one pass
with rooted string
accumulation and concatenations, not a measurement pass or one-allocation scheme;
hooks are not repeated to calculate output size.
See [`tests/printing.nov`](tests/printing.nov), whose marked converter is named
`format`.

### Explicit stringify converters

Place argument-free `@[stringify]` on an ordinary immutable container method with
a body. At most one method per struct, union or enum may be marked, and the
annotation cannot be repeated on that method. Its name is arbitrary; its exact
signature must be `(SelfType) -> str` or `(&SelfType) -> str`, with one exact
containing nominal value or readonly reference parameter and an immutable string
result. Mutable references and references to other types reject. Parameter names are
unrestricted, and aliases of the exact nominal type and `str` are accepted.
An ordinary method in a generic container is allowed: its signature is checked
against the concrete container instance. The converter cannot have its own generic
function parameters or combine `@[stringify]` with `@[noreturn]`, `@[test]`,
`@[export]` or `@[extern]`. Top-level/local functions, mutable declarations,
bodyless functions, fields and type aliases cannot be marked.

```nov
let Entry = struct {
    name: str,

    @[stringify]
    let format: (entry: &Entry) -> str = "entry:{entry.name}"

    let toString: (entry: Entry) -> str = "ordinary:{entry.name}"
}

let main: () = {
    let entry = Entry.[name = "Ada"]
    @println(entry, [entry], "{entry}")
    @println(entry.toString())
}
```

The first line is `entry:Ada [entry:Ada] entry:Ada`; the second is `ordinary:Ada`.
There is no magic method name: an unmarked `toString` is an ordinary callable
method and has no effect on printing or interpolation, even if its signature
matches. Without a marked converter, recursive default formatting applies.
Marked methods also remain ordinary callable methods (`entry.format()` or
`Entry.format(&entry)` for the readonly-reference form). Cross-file implicit
conversion requires `@[public]` on
the marked method itself; a public container alone does not expose it. Private or
malformed marked converters diagnose rather than enabling structural fallback,
including when nested. Diagnostics refer to `@[stringify]`: invalid placement,
arguments, repetition or incompatible annotations reject at declaration collection;
a second marked method diagnoses with a note to the first; inaccessible or
non-exact converters reject when conversion is requested.

Prefer readonly-reference receivers for large structs and unions. Implicit
formatting borrows the already-evaluated value only for the converter call,
including rvalue temporaries and nested elements/fields/payloads. Temporaries and
managed owners stay alive through the call; the reference cannot be copied,
captured, stored or returned. Existing by-value converters remain supported.
Top-level conversion still runs once before the next print argument or placeholder
is evaluated; nested hooks run once in traversal order. Static borrow/effect checks
still reject mutation conflicting with live views or traversal loans. `@TypeOf`
validates availability, exact signatures and visibility without running converters.

Print contexts also recognize compile-time type syntax:

```nov
let MyType = struct { ready: bool, }
let Ints = []int
let main: () = {
    @println(int, []int, MyType, (int)->bool)
    @println("{int} {MyType} {Ints}")
}
```

These emit static strings, not runtime type values. Aliases display canonical,
unqualified names; native `int`/`uint` display `iN`/`uN` at the native width
(for example `i64`/`u64` on a 64-bit target), function types display `(iN) -> bool`,
and concrete generic instances display names such as `Box(bool)`. Inline `[]int`
in interpolation is not accepted by the existing parser grammar; an alias such as
`Ints` works. This adds no builtin or general runtime type-value support.

`@as(T, value)` supplies an explicit expected type inside a function body:

```nov
let main: () -> void = {
    @println("{@as(int, 1)}", @as(uint, 1))
    let numbers = @as([]int, [1, 2])
    @println(numbers[0])
}
```

The first argument uses annotation type syntax, including supported array and
function types; it is not evaluated as a value. The second argument is evaluated
exactly once and checked against that canonical type. Boolean, string, function
and void values are supported as well as floats and contextual numeric/array literals.
The enclosing context must still match exactly: `@as(int, @as(uint, 1))` is an
error, not a signedness conversion. There is no widening, narrowing, numeric cast,
type-alias evaluation or general type-value inference. Ascription adds no array
copy boundary; existing local, argument and return sharing rules still apply.
Interpolation accepts ascription within its existing bounded expression grammar
(quoted string literals and unnamed function parameter types work; named
parameter colons inside interpolation remain unsupported).

An arithmetic regression program is [`tests/checkout.nov`](tests/checkout.nov):

```sh
nov run tests/checkout.nov
# 3 6750
```

It computes the discounted total in cents for three items priced at 2500 each,
using typed globals, locals, parameters, block results, function calls and printing.
Quantity is printed
as `uint`; arithmetic uses `int` consistently. No implicit signed/unsigned
conversion is introduced; the count argument has its own `int` context.

Function blocks use their final expression as the result, including with a newline
before `}`. Empty blocks and blocks ending in a declaration produce `void`.
Statements and initializers execute left to right; a local becomes visible only
**after** its initializer: `let x = x + 1` reads an outer `x`, or diagnoses
an unknown name if none exists. Inner block locals, function parameters, and
loop/match bindings may hide outer user names, including globals, types and import
namespaces. Lookup selects the nearest binding; scope exit restores the outer one.
Same-block declarations and function parameters must be unique; primitive type
names remain reserved. Types and values share name lookup: a value hiding a type
causes `expected a type, found a value` in type positions. Shadowing does not relax
reference lifetime/escape restrictions or change existing borrow identities.
Non-final expressions must return `void`; explicit value-discard syntax is not
implemented yet. See `tests/shadowing.nov` and `zig build test-cli-shadowing`.

```nov
let twice: (value: int) -> int = {
    let result: int = value + value
    @println(result)
    result
}
let main: () -> void = {
    let answer: int = twice(21)
    @println(answer)
}
```

This prints `42` on two lines. Locals require an initializer. The annotation may
be omitted in `let name = expression` and `let mut name = expression` when the
initializer already determines a supported `bool`, integer (fixed-width or native
`int`/`uint`), float, rune, string, enum, record/union, range, function-value or array type. Examples include
`let ready = true`, `let result = value + 1`, `let callback = twice`, and
`let mut copy = values` for an already typed array. Calls, indexing, `@len(value)`, and
block/conditional results use the same bidirectional rules as other expressions.
No type is inferred from later uses or from the enclosing function result for a
local initializer. `let n = 1`, `let n = -1` and `let n = 1 + 2` infer `int`
when no stronger initializer context exists; there are no widening conversions. Array literals infer
`[]T` from any already known storable element type, including nested arrays and ranges.
A later element can supply context to earlier literals: `let values = [0, typed_value]`.
Known element types must match exactly; no signedness or width widening occurs.
An expected `[]T` takes precedence and checks every element against `T`, including
literal bounds. Without stronger context, `[1, 2]` infers `[]int` and `[[1], [2]]`
infers `[][]int`. Empty `[]` (including unresolved nested empty arrays) still needs
an element type.
Inferred arrays keep the same shared-handle and GC-root semantics
as annotated arrays. See [tests/inferred-locals.nov](tests/inferred-locals.nov).

Explicit annotations remain supported, including immutable `void` values and
function values with unnamed parameter types (e.g. `let callback: (int) -> int = twice`).
Function expressions and nonrecursive local function definitions support automatic
captures, as described under [Functions](#functions). Inferred `void` locals,
and labels remain unsupported. Mutable locals use `let mut` and support
existing storable runtime values (not `void`). Direct
identifier assignment (`n = value`), numeric `+=`, `-=`, `*=`, `/=`, and integer-only `%=`
return `void`; a block ending in assignment therefore also returns `void`.
Assignments require a mutable local or global, not a parameter. RHS types must
match exactly, without implicit numeric conversions. Compound assignments read
the old local value before evaluating the RHS, then apply the existing
integer wrapping/division or IEEE float rules and store once. RHS effects can update the same local;
the compound calculation still uses the captured old value. A returning RHS exits
without performing the pending store. Mutable initializers execute exactly once,
before the local is visible; each later read captures its current value. Updates
to outer locals persist across selected conditional branches and short-circuit
RHS regions; skipped regions do not read or write their locals. Slots remain
lexically scoped and separate sibling blocks may reuse names.
Global initializers are restricted to compile-time-known data, not arbitrary blocks of runtime code.

Boolean `and`/`or` evaluate the left operand exactly once, then evaluate the right
operand only when needed (`and`: left is true; `or`: left is false). Both operands
must typecheck as `bool`, even when the RHS will be skipped at runtime. RHS blocks,
local initializers, calls, printing and arithmetic panics are all conditional;
other expressions and call/print arguments retain left-to-right evaluation.
Nested operators merge only their boolean result, not RHS-local values. The IR
stores nestable RHS instruction ranges in the owned function body; verification
rejects crossing ranges, forward references and references escaping a region.
The C backend emits conditional blocks, never eager RHS temporaries. This does
not add new global initializer forms.

`if` conditions must be `bool` and execute exactly once. Only the selected branch
executes, including its local initializers, calls, printing and arithmetic panics;
both branches are typechecked. Braces are mandatory, with `else if` chains allowed.
An explicit `else` requires matching result types on paths that continue (including
`void` and function values); returning paths do not contribute a merge value. A surrounding result/argument/annotation type or either branch
can supply the type context before fallback; two otherwise unconstrained integer
branches infer `int`. There are no implicit numeric conversions. Without `else`, the expression
is `void`, and its then-branch must either produce `void` or return from the function. Each branch has its own lexical scope;
branch locals cannot escape or become visible in the other branch. Conditional
regions nest with `and`/`or`, and IR verification rejects cross-branch references
and escaping private values.

```nov
let magnitude: (n: int) -> int = if n < 0 {-n} else {n}
let main: () -> void = {
    let answer: int = magnitude(-42)
    if answer == 42 {@println(answer)}
}
```

Explicit `return expression` exits the enclosing function, even inside nested
blocks, local initializers, call arguments, conditional branches or short-circuit
RHS blocks. The expression is checked against the **function's result type**, not
the surrounding block/argument type. It is evaluated once before returning;
later effects in that execution path do not run. A bare `return` requires a
`void` function; `return` with a void expression is also valid. Existing parser
rules apply, including one-newline expression continuation; use `{return}` for a
bare-return expression body before another declaration.

```nov
let magnitude: (n: int) -> int = {
    if n < 0 {return -n}
    n
}
```

A branch that returns does not need to supply the conditional's value. An `if`
without `else` can return early and still leave a reachable fallback, as above.
If both branches return, the conditional does not continue. An `and`/`or` RHS may
return, but the skipped-RHS path still continues with the boolean result. These
rules do not fold constant conditions: both conditional paths are checked even
when a condition is a literal. Statements after an unconditional return (including
a nested block or `if` whose branches both return) are diagnosed as unreachable.
Non-void functions still require a correctly typed final value on every path
that reaches the end. IR verification checks return operands, signatures,
region-private references and terminal tails; C emission merges only continuing
paths and never reads a value from a returning path.

Condition-based `loop condition { ... }` expressions without `else` return `void`.
The condition must be `bool` and is evaluated before **every** iteration, including the first,
using the current local state. False skips the body and exits. With no continuation,
normal body completion and unlabeled `continue` reevaluate the condition. With a
continuation, `loop condition : update { ... }`, normal body completion and a
body-side `continue` execute `update` before reevaluating the condition. A `continue`
inside the condition or continuation goes directly to the condition; it does not
execute or restart the continuation. `break` and `return` skip the continuation.
Unlabeled `break` exits the innermost loop. Both controls also work in nested blocks, initializers,
branches, arguments and short-circuit RHS regions, without evaluating the rest of
that path or performing a pending assignment. Within a nested loop's condition,
they target that nested loop. `return` still exits the enclosing function.

The body must produce `void` on paths that continue; a terminal `return`, `break`
or `continue` needs no result. Its lexical scope is fresh each iteration: local
initializers execute again, body-local slots do not escape, and updates to outer
mutable locals persist. Condition, body, and continuation blocks have separate
lexical scopes; the continuation cannot access body locals. All regions are checked
even when the condition is literally false. Without `else`, conditional loops remain
`void` and reject value breaks.
Statements after an unconditional loop control
within a block are unreachable. Existing one-newline expression continuation
also applies to `break`: use `{break}` before a following expression to keep the
break bare.

```nov
let main: () -> void = {
    let mut n: int = 0
    loop n < 5 {
        n += 1
        if n == 2 {continue}
        if n == 4 {break}
        @println(n)
    }
    @println(n)
}
```

This prints `1`, `3`, and `4` on separate lines. Unconditional loops can produce a
value with `break expression`; the loop's expected type constrains the expression,
or a known break-value type supplies inference. Break values must have exactly
compatible types; bare `break` produces `void` and cannot mix with nonvoid breaks.
Context and typed sibling break values win before fallback; `loop {break 1}`
otherwise infers `int`. As with returns and
assignments, array break values share handles; immutable strings share
storage. Inner loops have independent break-value scopes.

```nov
let answer: () -> int = loop {
    let val: int = 42
    break val
}
```

Unconditional `loop : update { ... }` also supports continuation clauses and value
breaks. Continuing body/continuation paths must still produce `void`. A nonvoid
loop requires a value-carrying break; loops with only `return`/`continue` do not
acquire a special never type. Loops are otherwise conservatively considered able
to finish. See `tests/loop-values.nov` for a search loop returning its result.

Conditional loops with `else` yield either a break value or the exhaustion result:

```nov
let contains: (begin: int, end: int, needle: int) -> bool = {
    let mut n = begin
    loop n < end : n += 1 {
        if n == needle {break true}
    } else {
        false
    }
}
```

`else` executes exactly when the condition becomes false, including before the
first iteration. Breaks from the condition, body, or continuation skip it; returns
exit the function without running it. Continuing `else` results and break values
must have exactly compatible types. Expected context, a known break type, or the
`else` result can supply inference in either direction before integer fallback,
without widening. Array results share handles at break and exhaustion value boundaries; strings
share immutable storage. A terminal `else` (`return`, outer `break`, or outer
`continue`) contributes no merge value. If it is terminal and no path breaks from
the loop, the whole expression is terminal; this does not introduce a never type
for unconditional loops.

The exhaustion branch has its own lexical scope **outside the completed loop's
control scope**: its unlabeled `break`/`continue` target an enclosing outer loop,
including the outer continuation routing, or diagnose if there is none. It cannot
restart the completed loop. Nested loop conditions/bodies retain independent result
contexts. `loop { ... } else { ... }` remains rejected: unconditional loops have no
condition-false exhaustion path. Newline handling matches `if`/`else`: keep `else`
on the same line as the closing body brace; a newline after `else` before its block
is not accepted.

Loop IR owns separate condition, body, optional continuation, and optional exhaustion
ranges, with checked break operands/result types and explicit terminal merges.
Verification checks nesting, terminal paths, and region-private references. Only outer slots carry mutable state across
backedges. C emission evaluates ordered instructions in the correct region, rather
than hoisting snapshots before the loop. Managed loop results stay rooted across
allocations and function returns. Bounded ascending exclusive/inclusive integer
range loops reuse this IR with endpoint snapshots and a private counter. Inclusive
continuations exit at the endpoint before adding one, so even MAX cannot overflow.
General iterators and labels remain unsupported and diagnosed.

Format files in place with `zig build run -- fmt file.nov`, or use
`zig build run -- fmt --check file.nov` to check formatting without writing.
Simple, comment-free single-expression blocks can format inline as `{ x > y }`.
A typed function declaration with one ordinary expression instead drops its body
braces when the resulting physical line fits within 100 Unicode scalars:

```nov
let greater: (x: int, y: int) -> bool = x > y
```

Long bodies keep their braces. Body comments, declarations, assignments and
control-transfer statements also keep braces, as do closures whose syntax requires
`(x) { ... }`. Existing brace-less functions are not rewritten to add braces.
This is the formatter's only token-changing normalization: it verifies the
remaining syntax and comments after removing only eligible function-body braces.
Loop bodies always expand. `if`/`else`
branches can stay inline only in value-producing positions, such as an initializer,
operand, argument or returned value, not as standalone statements. An `if` without
`else` expands. This is a syntactic decision: explicit `void`/omitted function
results are statements; inferred closure tails are potential returned values.
Function argument and parameter lists expand vertically **only when they end in
a trailing comma**. Without one, list separators stay inline regardless of source
newlines or line length; comments and multiline expressions retain their necessary
internal breaks. This also applies to function types, builtins, type calls,
array literals and struct/union constructors, including anonymous and positional
structs. A union payload can carry a final comma: `Message.some[value,]` requests
vertical formatting; `Message.some[value]` stays inline. Ordinary indexing and
slicing do not accept such a comma.

Field-only `struct { ... }`, `union { ... }` and `enum { ... }` type constructors
use the same rule. Their final field comma is optional; commas between fields
remain required. Type containers with methods or declarations retain the line
breaks required by their member syntax. Empty constructors stay compact.
The formatter preserves commas rather than inserting or removing them:

```nov
let valid = std.array.filter(raw, (score) { score >= 0 })
let explicit = std.array.filter(
    raw,
    (score) { score >= 0 },
)
```

Compact blocks still expand when their entire physical line exceeds **100
characters** (Unicode scalars), including indentation, surrounding code and
trailing comments. Conditional branches share that width decision. A function
body can therefore expand while its parameter list stays inline; the trailing
comma rule takes precedence over width for argument, parameter and constructor
lists. Tokens such
as long string literals are never split. Blocks with declarations, multiple
statements, comments or multiline contents keep their expanded layout.
Both commands accept multiple files and directories:

```sh
nov fmt src examples --exclude src/generated --exclude examples/broken.nov
nov fmt --check . --exclude vendor
nov fmt - < input.nov > formatted.nov
nov fmt --check - < input.nov
```

Directories are scanned recursively for case-sensitive `.nov` filenames only;
explicit files retain the previous behavior and need not have that extension.
Hidden directories are included: there are no implicit ignore rules. Repeatable
`--exclude <path>` options exclude literal files or whole directory subtrees,
including explicit inputs, with path-component boundaries (`vendor` does not
exclude `vendor-old`). Paths are resolved lexically against the working directory;
`..` and trailing separators are normalized. Exclusions are not globs, basename
patterns, or gitignore rules. Existing exclusion targets are also resolved so file
symlink aliases cannot reinclude an excluded target. Missing exclusions are valid.

Directory symlink entries are skipped, even as explicit inputs; scans never recurse
through them. Explicit paths may still contain symlink ancestors resolved by the OS.
File symlinks are supported: replacement updates the resolved target and preserves
the link. Broken/cyclic selected file links are errors. Inputs are sorted by normalized
absolute path (bytewise, case-sensitive), and repeated/overlapping inputs and file
symlink aliases are processed once per resolved path; the first sorted alias is used
for reporting. Hard-link identity is not deduplicated. Successful writes report one
absolute path per changed file to stderr in sorted order; unchanged files are silent.
Traversal errors are reported in sorted traversal order before file processing.
Unreadable inputs, traversal errors, invalid or unsupported sources fail the command
but do not stop other selected files. An empty or fully excluded selection succeeds.
`--check` never writes or reports successful changes: unformatted inputs receive
stderr diagnostics and cause exit status 1 (as do other input errors).

`-` must be the sole input and cannot be combined with `--exclude`; build/run flags
and `--semantic` remain invalid for `fmt`. Stdin formatting writes only validated
formatted source to stdout, with diagnostics labeled `<stdin>` on stderr and no
changed-file report. `--check -` emits no source, succeeds for already formatted
input, and otherwise diagnoses the input and exits 1. Empty stdin succeeds. Both
file and stdin sources have a 1 MiB limit; NUL bytes are rejected. Input validation
failure emits no partial formatted source (an output I/O failure can still leave a
partial stream).

File replacement is atomic and retains permissions. A source-content recheck refuses
to overwrite concurrent edits detected before rename. There is still a final rename
race, and traversal/path resolution is not a security boundary against concurrent
symlink changes. Ownership, hard-link relationships and other metadata are not
promised to survive replacement.

Formatting supports scalar `let`/`let mut`
declarations, literals and operators, function signatures and bodies, calls (including
`@print`/`@println`), local blocks, `if`/`else if`/`else`, condition and unconditional
loops with optional continuation clauses, conditional-loop `else` and value breaks,
returns, unlabeled `break`/`continue`, and direct identifier assignments (`=`, `+=`, `-=`,
`*=`, `/=`, `%=`). Supported array annotations (including nested `[]T`),
literals (including empty `[]` and nested literals), indexing (including negative
indices), `@len(value)` calls, and plain `name[index] = value` stores are also supported.
Nonempty blocks use four-space indentation. Function parentheses,
list commas (including trailing commas), precedence, comments, and multiline
continuations are preserved; no grouping parentheses are invented.
This is syntax formatting, not semantic validation: existing literal/bitwise/shift
formatting does not make those forms executable. Array formatting does not check
expected literal types, scope, mutability, or whether a base is an array; it does
not extend global initialization rules or add new language semantics. Other members,
indexed compound stores and stores through computed bases remain unsupported.
Mutable/escaping array views, general pointers (beyond bounded local references),
other unsupported memory/container forms, labels, iterator/other unsupported loop forms, attributes, quoted identifiers,
BOMs and shebangs remain unsupported or invalid. Unsupported syntax is reported
without modifying the file. Formatted output is reparsed and checked for structural,
token, and comment preservation before atomic replacement; any failed preservation
check also leaves the file unchanged.
Declarations are separated by newlines; EOF also terminates a complete declaration,
so the final newline is optional. Formatting adds a final newline.

## Testing Nov code

`nov test file.nov` runs top-level `@[test]` functions in that file, in source order.
Tests must be ordinary immutable `() -> void` functions with bodies. No Nov `main`
is required, and an ordinary `main` is not executed. Imported files provide helpers
and types, but their tests are not automatically selected.

```nov
let add: (a: i32, b: i32) -> i32 = a + b

@[test]
let addition: () = {
    @assert(add(19, 23) == 42)
    @assert(add(-7, 7) == 0, "addition handles negative operands")
}
```

`@assert(condition)` and `@assert(condition, message)` require a bool condition and
an optional string message, and return void. Both arguments follow ordinary eager,
left-to-right evaluation, exactly once—even when the assertion succeeds. A failure
prints `path:line:column: assertion failed`, optionally followed by `: message`,
and terminates the process with exit status 1. Assertions work in ordinary functions
too and remain enabled in every debug/release mode.

Test declarations are excluded from ordinary semantic checking and emission:
their signatures, bodies, imports and generic demands are ignored by normal builds.
Source syntax is still parsed and attribute placement is validated. Neither ordinary
code nor other tests may call or extract a test function, even if it is public.
Tests cannot also be extern, export, noreturn, methods or generic containers.

The command compiles one executable, then runs each test in a fresh subprocess.
Panic, nonzero exit or a crash fails that test without stopping the remaining tests;
there is no panic recovery or stack unwinding. Child output is inherited, each test
gets a `PASS`/`FAIL` result, and a final summary reports passed, failed and total counts.
The command exits 0 only if compilation and every test process succeed. Empty suites
still compile and report `0 passed; 0 failed; 0 total`.

`--cc`, `--debug`, `--release` and `--lib-dir` use the same compiler and installed-
stdlib rules as build/run; default C optimization is `-O3`. Processes run sequentially,
inherit the environment and share the filesystem; this is memory isolation, not a
sandbox. Temporary generated files/executables are removed on completion and errors.

- `--filter <text>` selects test names containing the case-sensitive substring,
  retaining source order. An empty filter selects all; no matches is an empty suite.
  Unselected test signatures/bodies and their semantic demands are ignored, but
  syntax and attribute errors still diagnose.
- `--timeout-ms <milliseconds>` sets a positive per-test execution limit (maximum
  4294967295). A timed-out child is killed and reaped, reported as failed, and the
  remaining tests continue. Timing uses a monotonic clock with polling up to 10 ms;
  the limit excludes C compilation and does not manage descendant processes.
  There is no timeout by default. Both options are test-only.

```sh
nov test tests/tests.nov --filter array --timeout-ms 20000
```

[`tests/tests.nov`](tests/tests.nov) is a conformance regression covering
arithmetic, arrays and standard-library Option, with commands
in its opening comments. Other feature regressions also live in `tests/` and run
with `nov test tests/<file>.nov`.

For a concise educational guide to test syntax rather than regression coverage,
see [`examples/test.nov`](examples/test.nov).

# Concepts

## Comments
Regular comments start with `;` and end on a newline.

Doc comments start with exactly three semicolon (i.e. `;;;` but not `;;;;`).
Doc comments are used to automatically generate documentation.

## Functions
Nov functions can be understood as lazy or postponed expressions that takes parameters.

Parameters are immutable by default.

### Function expressions and closures

A function expression places its block directly after the signature, without `=`:

```nov
let double = (value: int) -> int { value * 2 }

let makeAdder = (base: int) -> (int) -> int {
    (value: int) -> int { base + value }
}

let addFive = makeAdder(5)
@println(addFive(3)) ; 8
```

The binding infers the function type. Parameter names are required, but their
types can be omitted when an expected function type, call arguments or body
constraints determine them. Braces are mandatory; there is no `=` before the body.

```nov
let std = @import("std")
let doubled = std.array.map([1, 2, 3], (x) { x * 2 })
let total = std.array.fold(doubled, 0, (sum, x) { sum + x })
let increment = (value: int) { value + 1 }
let callback: (int) -> int = (value) { value + 1 }
```

Omitting a function expression's result annotation infers its result from the
final expression and explicit returns. A statement-ended body produces `void`;
terminal-only bodies also infer `void`. For example, `() { @println("hello") }`
is a void function, while `() { 42 }` returns `int`. Mixed inferred/typed parameters
and explicit results such as `(x, y: int) -> int { x + y }` are supported.
Inference is bounded and does not create implicit generic functions: standalone
`(x) { x }` is ambiguous without context. Use backtick variables for reusable
generic functions; recursive inferred signatures may require an explicit result.
No type is inferred from a binding's later uses.

Existing `let double: (value: int) -> int = value * 2` declarations remain valid;
omitting the result in a declaration annotation still means `void`. The expression
form also works for module functions, methods and `@[test]` functions. See
[`tests/inferred-closures.nov`](tests/inferred-closures.nov).

At module scope, a function annotation on a declaration is treated as the
function's own signature, not as a type context for a closure initializer. For
example, this does **not** define the intended addition function:

```nov
let add: (int, int) -> int = (a, b) { a + b }

let main: () = {
    @println(add(27, 40))
}
```

Here `add` is interpreted as a function taking two unnamed `int` parameters
whose body returns the closure `(a, b) { a + b }`. Its declared result is `int`,
so checking fails: the body produces a function rather than an integer. The
current "exactly identical types; no implicit conversions" diagnostic can be
misleading here; this is not a numeric conversion problem.

Put the parameter names in the declaration signature instead:

```nov
let add: (a: int, b: int) -> int = a + b
```

Alternatively, omit the declaration annotation and use a typed function
expression:

```nov
let add = (a: int, b: int) -> int { a + b }
```

Both forms define the intended addition function; calling `add(27, 40)` produces
`67`. This module-scope distinction does not rule out contextually typed local
callbacks such as the `callback` example above.

Referenced outer bindings are captured automatically when the function expression
is evaluated:

- Immutable bindings and parameters capture values: scalars copy, structs/unions
  copy inline and shallowly, and array handles and immutable string descriptors
  remain shared. Capturing an array does not detach its storage.
- Mutable bindings capture shared GC-managed cells. The outer binding and every
  capturing closure observe the same updates, even after the defining function
  returns. Ordinary reads use the same shallow value rules; use `@clone` when
  independent array storage is required.
- Copying or passing a function value shares its environment and captured cells;
  it does not repeat capture evaluation or deep-copy the environment.
- Captures propagate through nested closures. GC retains environments, cells and
  their managed contents; no stack reference escapes.

```nov
let mut count: uint = 0
let increment = () { count += 1 }
increment()
@println(count) ; 1
count = 10
increment()
@println(count) ; 11

let saved = count
let snapshot = () -> uint { saved } ; explicitly take a readonly snapshot
```

Captured mutable cells are shared state, **not** exclusive scoped `&local` loans.
Borrowed bindings cannot be captured. Scoped borrows of captured values remain
possible inside a closure, but calls while a loan of shared captured storage is
live are conservatively rejected: the callee could access the same cell. Calls
are also rejected during ordinary iteration over a mutable array captured by a
closure. This covers methods, pipes and implicit conversions, and uses finalized
capture information: even a capture discovered later can make an earlier loop call
unsafe on a backedge. These conservative restrictions await effect analysis.

Functions may be returned, passed, assigned, and selected by control flow using
exact existing function types. Recursive local definitions, escaping reference
capabilities and function-valued C ABI boundaries remain unsupported. Struct
function fields are supported as described under [Struct](#struct). Shared captures are single-threaded; no concurrency
semantics are introduced. See [`tests/closures.nov`](tests/closures.nov).

### Inferred generic functions (bounded executable subset)

Named generic functions and local generic closures support direct calls and
contextual specialization as function values, using backtick type variables in
their signatures. A backtick marks an inferred type, not a runtime or explicit
compile-time argument:

```nov
let first: (items: []`T) -> `T = items[0]
let add: (x: `a, y: `b) -> `c = x + y

let items: []uint = [1, 2]
let head = first(items)       ; uint from a typed runtime argument
let sum: uint = add(1, 2)    ; expected result and body constrain all three types
let text = add("hel", "lo") ; string
```

Same-named variables agree; distinct names are related by exact body constraints.
Inference combines typed runtime arguments, the expected call result and supported
body constraints. Existing integer/string `+` requires one exact supported type
for both operands and result. Exact argument, expected-result and body constraints
win before integer fallback: `let sum = add(1, 2)` infers `int`. There are no
implicit conversions. An identity call `id(1)` likewise infers `int` without other
context; an expected `u8` result or a correlated typed `u8` sibling can select `u8`
before fallback.

Signatures may contain nested arrays, function types and nominal generic-container
templates such as ``Box(`T)``. Concrete function values can be passed to generic
functions with function-typed parameters. Top-level functions, imported/public
aliases, namespace static functions and generic-container static/sibling methods
support direct calls; aliases share canonical specializations. Generic instance
methods also infer method-local backtick variables:

```nov
let Box: (T: type) -> type = struct {
    value: T,
    let map: (self: Box(T), convert: (T) -> `U) -> Box(`U) =
        Box(`U).[ value = convert(self.value) ]
}
let identity: (x: `V) -> `V = x
let toBool: (x: uint) -> bool = x == 7
let number = Box(uint).[ value = 7 ]
let mapped = number.map(toBool)             ; Box(bool)
let same: Box(uint) = number.map(identity)  ; contextual generic callback
```

The concrete receiver container binds `T`; explicit arguments, callback signatures,
the expected result and supported body constraints infer method-local `U`. Static
`Box(uint).map(number, toBool)` and instance `number.map(toBool)` calls share the
same canonical specialization, including through imported/public aliases. Existing
public/private access and field-before-method lookup rules still apply. A by-value
nominal receiver evaluates and snapshots once **before** explicit arguments,
which evaluate once left-to-right. Methods may instead declare `&Self` or
`&mut Self` receivers under the [mutable receiver contract](#mutable-method-receivers).
Bound method values (`number.map`) are unsupported; callable fields use ordinary
function calls without receiver insertion.

A named generic function also specializes as a value when an exact concrete
function type is expected, using existing syntax:

```nov
let identity: (x: `T) -> `T = x
let apply: (f: (`T) -> `U, x: `T) -> `U = f(x)

let callback: (uint) -> uint = identity
let cast = @as((uint) -> uint, identity)
let answer = apply(identity, @as(uint, 42)) ; uint from the other argument
let contextual: uint = apply(identity, 42) ; expected result constrains the callback
```

Callback inference is bidirectional: it combines the callback signature, other
arguments, expected result and supported body constraints until the signature is
concrete. Specialization produces an ordinary function reference to the demanded
canonical specialization, not a runtime-polymorphic or unspecialized function
value. Inference does not duplicate runtime evaluation; callees and arguments
retain their existing once-only evaluation order. Typed assignments, function
results, branches and arrays can also supply an exact function-type context.
Aliases, imports/public reexports, namespace static functions and generic-container
static methods follow the same canonicalization and existing visibility rules;
contextual specialization does not expose private members.

Without enough context, `let callback = identity` remains ambiguous, while
`apply(identity, 42)` resolves to `int` through integer fallback after exact
constraints. Conflicting signatures are errors; no implicit conversion is introduced. No new parser or explicit specialization syntax is needed.

Body inference is deliberately bounded. It gathers constraints from parameter/local
reads and explicitly typed globals, string/rune/bool literals, boolean operations,
exact operand relationships for arithmetic/bitwise/comparison operations, array
indexing/literals, string indexing, known record fields and array/string/finite-range `@len(value)`,
block bindings, `if/else`, conditional/unconditional loops, scoped returns and
breaks, `@as`, supported direct calls and concrete function-value calls. Integer
literals supply deferred `int` fallback candidates only after exact constraints;
index operands do not supply inference constraints. These relationships do not expand operator support:
ordinary checking of the specialized body still validates every operation. Forms
outside this solver subset are not general inference rules; if resolving a type
requires an unsupported constraint, compilation gives an explicit unsupported-
inference diagnostic. If types are otherwise resolved, ordinary body checking
still applies. Terminating paths (including direct `noreturn` calls and `@panic`)
do not contribute false `void` constraints; bare returns do constrain the enclosing
result to `void`. This is internal control-flow tracking, not a new source type.

Local function expressions can introduce their own inferred type variables, as
can typed local function declarations:

```nov
let apply: (callback: (`T) -> `T, value: `T) -> `T = callback(value)
let main: () = {
    let identity = (value: `T) -> `T { value }
    let local: (value: `U) -> `U = { value }
    let direct = identity(true)
    let callback: (uint) -> uint = local
    let contextual: uint = apply(identity, 42)
    @println(direct, callback(7), contextual)
}
```

Direct calls, exact expected function types and bidirectional callback inference
use the same bounded constraints and ambiguity/conflict rules described above.
Generic closures may also appear inline as callees or contextual callbacks.
Inside a generic body, enclosing type variables retain their substituted types;
a local signature may introduce additional inferred variables.

Captures are evaluated **once at template creation**, not at specialization or
call time, even if the template is never specialized. Immutable bindings and
parameters snapshot values shallowly, retaining shared array handles and immutable
string descriptors. Mutable bindings share the same GC-managed cells across every
specialization and copied specialized function value. Specializing or copying
does not recapture or clone the environment. Each runtime factory call or loop
evaluation creates a distinct environment, even when specialization code is
reused. Escaping specialized values keep their environments and captured contents
reachable through GC, including transitive captures through ordinary closures.
The existing borrowing and captured-shared-storage call restrictions still apply.

A local template binding is immutable and is not itself a first-class runtime
function value: an exact concrete context must select a specialization before it
can be copied, passed or returned. For example, `let copy = identity` is ambiguous;
`let copy: (bool) -> bool = identity` is supported. Module-scope inferred generic
function expressions remain unsupported; use named generic declarations there.
Local recursion, runtime-polymorphic unspecialized generic values and explicit
function specialization syntax remain unsupported. See
[`tests/generic-closures.nov`](tests/generic-closures.nov) for local generic
calls, callbacks, shared captures and escaping specialized values.

Specialization is demand-driven and canonical, bounded to 64 expansion levels and
1024 specializations per defining module; inference is bounded to 8192 terms and
128 levels. Unused generic bodies are not type-checked. Failed/OOM lowering rolls
back partial specializations and demands; speculative result probes do not publish
methods, specializations, declaration IDs or body/worklist demands. Fresh nominal
result layouts can supply inference constraints without depending on earlier
instantiation order. See
[`tests/generic-functions.nov`](tests/generic-functions.nov).

`#` is separate: it denotes **accepted explicit compile-time arguments**, not
inferred type variables. Implementation is explicitly deferred; see [Comptime](#comptime).

### Other function syntax

The examples below mix implemented forms with older design sketches. Pointer
parameters using the old `*mut` spelling are historical sketches.
Explicit `#` compile-time arguments are accepted design, with implementation deferred. Safe `&T` / `&mut T` reference parameters
are implemented under the [reference contract](#local-static-borrowing); these old
pointer sketches do not define them.

Parenthesis are specific to functions, whenever there is a parenthesis there is a function involved.
```nov
; signature: () -> void
let doNothing: () = {}

; historical pointer proposal only, not executable reference syntax
; signature: (*mut int) -> void
let retNothing: (x: *mut int) = {
    x += 1
}

; functions body doesn't need to be a block
; signature: () -> int
let ret2: () -> int = 2

; signature: (int, int) -> int
let add: (a: int, b: int) -> int = a + b

; return a positional anonymous struct (fields use .0 and .1)
let div: (a: int, b: int) -> @TypeOf(.[0, 0]) = {
    .[a / b, a % b]
}

; Accepted design: explicit compile-time type arguments; implementation deferred.
; # marks an explicit compile-time argument, not an inferred type variable.
; See Comptime; inferred generics instead use backtick type variables.
; design signature: (#type, any, any) -> bool
let eql: (T: #type, x: T, y: T) -> bool = x == y
eql(int, 1, 2) ; returns false
eql(int, true, 0) ; compile error

let add: (T: #type, x: T, y: T) -> T = x + y
; it's easy to create a custom function from a generic one
let addInt: (x: int, y: int) -> int = add(int, x, y)
addInt(1, 2) ; returns 3
add(str, "he", "llo") ; returns "hello"
add(bool, true, false) ; compile error: bool doesn't support `+` operator
```

## Block & Grouping
Blocks are expression, they are also used for grouping.
```nov
let x = {1} ; this is the same as `let x = 1`

let x = {1 + 1} * 3 ; x = 6

; we can do more complex things with blocks
; here x will be equal to "hahaha"
let x = {
    let max = 1 + 2
    let mut str = ""
    loop _ in 0..max {
        str += "ha"
    }
    str
}
```

## Containers
Containers are types that can have fields and declarations. Available
containers are [Enum](#Enum), [Struct](#Struct) and [Union](#Union).

[Arrays](#Arrays) are builtin containers.

Similarly to functions, brackets are specific to containers.

### Enum

#### Executable nominal enums

Unnumbered module declarations such as `let Kind = enum { not_found, permission_denied, io, }`
introduce nominal enum types. Different declarations are distinct even when their
names and tags match; module aliases preserve identity.

- `Kind.not_found` determines its own type. Contextual `.not_found` requires an
  expected enum type; bare tags do not infer a type. Tags use no brackets.
- Equality and inequality require exactly the same enum type. Enums are not
  integers: numeric conversions, arithmetic, ordering and integer-backed syntax
  are unsupported. Internal `uint32_t` ordinals are private implementation details,
  not an exposed numeric or FFI contract.
- Single-enum matches accept contextual or qualified tag patterns, `|` alternatives,
  and `_`. All tags must be covered or a final catchall supplied. Unknown tags and
  wholly covered prongs diagnose with related earlier-pattern notes; partially
  overlapping alternatives retain first-match behavior. Enum patterns do not bind
  payload captures. Patterns always use raw tag identity, bypassing equality hooks.
- Enum locals, parameters, returns, control-flow results, literal globals, flat
  record fields (including tag defaults), union payloads and generic type arguments
  work with exact nominal typing. `Result(uint, Kind)` supports ordinary `.!`
  propagation with exact error identity. Enum leaves need no GC roots.
- Static container methods and `@[public]` metadata follow the existing bounded
  container rules. Default printing/interpolation uses `Kind.tag`; an exact
  container method marked `@[stringify]` with signature `(Kind) -> str` or `(&Kind) -> str`
  overrides it, including for nested enum values, and runs once per encountered value.
- Enum instance calls such as `kind.eql(other)` use the value-receiver rules below.
  Enum arrays support exact-type element equality and membership. Explicit numbered
  values/backing types remain unsupported.

[tests/structured-errors.nov](tests/structured-errors.nov) uses an enum error
kind in a record payload, exhaustive error-message selection and special handling
for `.not_found`.

The numbered-enum example below remains design-only; its instance-call syntax is
supported for unnumbered enums.

Nov enums are just like C enums except that they can have methods and their fields are not global.

Overall enums are a nice way to represent tags or constant numbers.
```nov
let Season = enum {
    spring,     ; 0
    summer = 5, ; 5
    autumn,     ; 6
    winter,     ; 7

    let eql: (self: Season, other: Season) -> bool = {
        self == other
    }
}

let s1 = Season.spring ; type of s1 is inferred from the initializer
let s2: Season = .spring ; type of the initializer is inferred from the type of s2
s1.eql(s2) |> @println ; prints true

match s1 {
    .spring => ... ; do something
    _ => {} ; do nothing
}
```

### Struct

#### Executable nominal value structs

[tests/type.nov](tests/type.nov) runs unchanged through semantic checking,
format checking, C emission, and default/debug/release build and execution.
The delivered subset is deliberately bounded:

- An immutable module declaration `let MyType = struct { ... }` introduces a
  **nominal** type. Separately declared structs are distinct even with identical
  fields. `let Alias = MyType` preserves the original identity, fields and methods;
  aliases work in annotations, method signatures, constructors and static calls.
  Forward module type names and method signatures are supported.
- Named fields support every ordinary storable runtime type: `bool`, `rune`, integers
  (including `i128`/`u128` and native `int`/`uint`), floats, immutable `str`, enums,
  structs, unions (including Option/Result), arrays, functions/closures and ranges.
  Use existing explicit types or aliases, including `..uint` for a range. Semantic checking
  uses the same integer-width and literal-bound rules as scalar values. The C
  backend still supports only 8/16/32/64-bit integers: a reachable record layout
  containing a 128-bit field fails C emission with a backend width diagnostic;
  an unused record layout adds no backend requirement or emitted definition.
  Array element restrictions are unchanged. Fields end with a comma. A field may have a literal default of its exact type, with ordinary
  literal-bound checks. Defaults may also be empty or nested array literals;
  nonempty leaves use the existing bool, integer, float, rune, string and enum
  literal rules. The field type supplies exact element types, including for `[]`.
  Defaults cannot call functions, compute values, reference globals or interpolate
  strings. Struct/union/function/range-valued default elements remain unsupported,
  but empty arrays of any ordinary storable element type are allowed. Recursive layouts (including
  cycles through array element types) and layouts deeper than 128 aggregate levels
  diagnose, including aliases/imports and late generic instantiations.
  `void`, compile-time `type`, namespaces, unspecialized generic templates and
  reference capabilities are not storable fields. Structural type/signature cycles
  remain rejected; function/reference edges do not consume inline-storage depth.
  No compile-time argument or new field-default evaluation is implemented: union,
  callback and range values must be supplied in constructors under existing rules.
- Construct explicitly with `MyType.[ x = 5, z = true ]` (or `Alias.[...]`).
  Empty `MyType.[]` works only when every field has a default. Unknown, duplicate,
  missing required and mistyped fields diagnose. Supplied expressions evaluate
  **once, left to right in source order**, independent of field declaration order.
  Omitted literal defaults are then inserted in declaration order and have no
  effects. Same-name shorthand `Type.[width, height]` means
  `Type.[width = width, height = height]`: each name is an ordinary scoped read
  checked against the field's exact expected type, with no implicit conversion.
  Shorthand and explicit fields may mix in source order; defaults follow all
  supplied fields. Imported types and generic aliases support the same syntax.
  Unknown/out-of-scope names diagnose even if the field has a default; existing
  unknown/duplicate/missing-field diagnostics remain. Array reads share handles;
  borrowed-value reads and captures follow the same shallow value rules.
  Union/enum payload grammar is unchanged (for example, `.item[.ready]` still
  supplies an enum literal). No new `use`/`pub` syntax is introduced.
  See [tests/constructor-shorthand.nov](tests/constructor-shorthand.nov).
  Contextual `.[ x = ... ]` uses an expected struct type and its existing scalar
  defaults. Without an expected nominal type, named and positional anonymous
  constructors infer structural types as described below. Old `MyType[.x = 5]`
  and `MyType[]` constructor spellings are rejected, not compatibility aliases.
- Read fields with `item.x`, including inside interpolation (`"{self.x}"`). Field
  lookup is type-directed: a record field named `len` is an ordinary field, read
  and written with `item.len`. `@len(item)` rejects a record even if it has a `len`
  field; the builtin accepts only arrays, strings and finite bounded integer ranges. Assignment, locals,
  parameters, returns, branches and loop results copy records inline and shallowly.
  Array fields share object handles through nested structs and active union payloads;
  strings share immutable descriptors, functions share environments/captured cells,
  and ranges copy typed bounds/inclusivity by value. Constructors, field/index
  reads, by-value receivers and pointee reads use the same rules. Replacing a record
  or one of its fields does not replace earlier copies, but mutating a shared array
  field is visible through every alias.
- Fields of a direct mutable local support `item.field = value` with exact bool,
  integer, float, rune, string, enum, struct, union, array, function or range type.
  Nested paths such as `item.inner.count += 1`
  and exact-type subrecord replacements are supported. Integer fields support `+= -= *= /= %=`, with the
  same wrapping/division/panic rules as scalar integers; float fields support
  `+= -= *= /=` with IEEE semantics; string fields support `+=`.
  These assignments yield void. A real struct field named `len` is writable;
  array/string lengths remain read-only.
- A compound reads the old field **before** evaluating the RHS once. After the RHS,
  the final store updates only that field of the **current local slot**. Changes
  made by the RHS to other fields, or to the whole record, are preserved except
  for the targeted field. Plain assignment does not read its old field. A terminal
  RHS skips the pending operation/store without undoing earlier effects. This uses
  stable local field storage, not a whole-record snapshot replacement.
- Array-valued fields support reads, exact-type replacement, `item.inner.values += rhs`,
  indexed replacement and integer indexed compounds on nested local/reference paths.
  Append/index updates capture the target array object before index/RHS effects
  and mutate that object, rather than writing a detached array back into the field.
  RHS rebinding of the field does not redirect the pending update; shared-object
  changes remain visible through aliases.
  Index evaluation, negative indices, bounds-check timing and terminal-control
  behavior follow the ordinary array rules below. Direct `items[index].field`
  mutation is still unsupported. Whole-record/record-element references also permit
  indexed updates through writable array fields (`p.items[i]` or `p.*.items[i]`).
  Array capability controls object mutation: even `&Holder` can mutate a `[]mut T`
  field, but replacing the field itself requires `&mut Holder`. Live views and
  element loans still prevent conflicting writes through aliases.
  See [`tests/array-fields.nov`](tests/array-fields.nov).
- Field replacement does not alter earlier inline record copies or immutable strings;
  mutation through shared writable array fields does affect aliases.
  Immutable record bindings/ordinary parameters (including `self`), union payloads/tags,
  temporary values and general pointer-based targets remain unsupported or
  diagnose immutable assignment. Bounded local element borrows support field updates
  as described under arrays. Reference-receiver methods use the bounded borrowing
  rules below, including ordinary struct field paths rooted in local storage.
  These borrows protect the whole owner rather than splitting it into field loans.
  See [tests/struct-mutation.nov](tests/struct-mutation.nov) and
  [tests/nested-structs.nov](tests/nested-structs.nov). Nested record copies
  have independent inline value storage but share array handles at every level;
  immutable string descriptors also share storage.
  C declarations follow dependency order and GC roots flatten all nested owners.
- Container declarations are ordinary explicitly typed functions, not runtime
  initializers. Methods have their own container scope; they can call sibling or
  recursive methods by name. Outside that scope use `MyType.method(args...)` (an
  alias works too). Parameters, including a parameter named `self`, are ordinary
  by-value parameters unless explicitly annotated as references. Instance syntax
  `item.method(args...)` supplies the explicit first argument; that parameter must
  be the exact nominal container type, `&Container` or `&mut Container` (its name
  need not be `self`). The receiver evaluates once before explicit arguments,
  which evaluate left-to-right. By-value copies and string sharing remain
  unchanged; reference receivers follow the rules below. Instance calls also work
  for non-generic unions and enums. Direct `@[noreturn]` method calls terminate
  control flow, including through instance syntax.
  Existing fields take precedence over method lookup; array/string `@len(value)` is
  a builtin, not a method. A bare `item.method` does not create a bound function or closure;
  explicit `Type.method` remains an ordinary unbound function value. Concrete
  generic union instances support these same method calls. Methods with their own
  backtick variables use the bounded instance inference described above.
  Container constants, nested type declarations, general type values
  and general C FFI layouts are unsupported. Struct globals support data-only initialization.
- Function fields use ordinary call syntax: `item.callback(args...)`, with no
  implicit receiver argument. The receiver expression and selected function value
  evaluate once before arguments; replacing that field while evaluating an
  argument does not change the pending callee. Fields take precedence over methods,
  and calling a non-function field is an error rather than a method fallback.
  `let callback = item.callback` reads an ordinary function value; pipes and
  explicit `reference.*.callback(...)` follow existing call/reference rules.
  Field calls do not grant implicit borrowing, receiver insertion or bound method
  values. See
  [`tests/storable-fields.nov`](tests/storable-fields.nov).
- Default printing/interpolation uses `MyType[ field: value, ... ]` (`MyType[]`
  when empty), recursively applying converters to nested fields/elements.
  An explicit `@[stringify]` container method `(MyType) -> str` or `(&MyType) -> str` overrides the whole
  value at any depth and stops recursion, allowing otherwise unprintable fields
  behind that hook. The parameter name is unrestricted, and aliases of the exact
  nominal type and `str` are accepted. Wrong signatures or inaccessible explicit
  hooks diagnose even when nested; fallback applies only when no hook exists.
  Each encountered hook runs once in traversal order. No global overload lookup is provided.
  The method name is arbitrary; unmarked `toString` methods have no formatting effect.
  Marked methods remain callable through ordinary static and instance syntax.
- Each print argument is evaluated, then (if it has an explicit hook) converted
  by **one** call to its marked converter, before moving to the next argument.
  Only after all arguments and top-level conversions finish does the final print operation
  write their values, separated by spaces, with the existing checked-write/flush
  behavior. Top-level hook effects can precede later argument effects; nested
  hooks instead run once during structural traversal and can interleave their
  effects with streamed output. Allocating methods return normal immutable strings.
- Declarations and methods are file-private by default. One argument-free
  `@[public]` exposes a supported immutable declaration across files, including
  structs, methods and module re-exports. Both file and named imports require
  public exports; cross-file printing requires `@[public]` on the `@[stringify]`
  method if an explicit hook exists. A private hook rejects rather than exposing
  structural fields.
  `@[private]` is unsupported. Duplicate, unknown or invalidly placed attributes
  diagnose. Visibility does not change C export policy.

C emission uses stack value structs with index-mangled fields and injectively
mangled method symbols. Reachable layouts precede function-pointer typedefs and
prototypes. Record temporaries live at function scope, including skipped-branch
slots; actual string `void *owner` and array header-pointer fields are rooted across
allocations, recursively through inline records.
String byte-data pointers (including static literals) are never traced. The
current uniform record path installs a GC frame even for scalar-only records;
this is implementation overhead, not heap allocation of the records themselves.

#### Array-valued field defaults

```nov
let Buffer = struct {
    bytes: []mut u8 = [],
    labels: []str = ["first", "second"],
    rows: []mut []int = [[1, 2], [], [3]],
}
let mut first = Buffer.[]
let second: Buffer = .[]
first.rows[0] = [9] ; second.rows[0] remains [1, 2]
```

Every construction materializes fresh recursive array backing. Explicit fields
replace their defaults without materializing the unused default. Generic fields
such as `values: []T = []` follow the same rule. Defaults remain literal data,
not runtime expressions or a new compile-time evaluator. See
[tests/array-defaults.nov](tests/array-defaults.nov) and
`zig build test-cli-array-defaults`.

#### Shared values and deferred optimizations

Ordinary array transfers copy a stable one-word object handle, regardless of
last use. Structs/unions remain inline shallow values: their array fields share
handles. Scalars, enums and ranges copy by value; strings copy shared immutable
descriptors. Only explicit `@clone` detaches array storage; slicing borrows a
readonly view without copying elements. Array defaults materialize separately per constructor.

The earlier last-use copy-elimination work is not the production array ownership
contract. Precise GC roots and payload validity checks remain required; temporary
roots may conservatively retain objects until slot reuse or function exit.
The large struct/union reference-callsite audit is still pending.

Copy-on-write is a **deferred, unaccepted proposal**, not the chosen implementation.
Capacity reuse, stack promotion, `Seq`, explicit `@move`, truncation, mutable views
and escaping views remain deferred; shared handles do not approve those designs.

#### Mutable method receivers

A nominal struct, union or enum method can declare an exact `&mut SelfType`
receiver and mutate it through explicit `self.*` access:

```nov
let Counter = struct {
    value: int,
    @[public]
    let add: (self: &mut Counter, amount: int) = {
        self.*.value += amount
    }
}
let main: () = {
    let mut c = Counter.[ value = 0 ]
    c.add(2)
    Counter.add(&c, 3)
    @assert(c.value == 5)
}
```

Instance calls implicitly supply a call-scoped reference for supported existing
local owners, array elements, or reference receivers (including reference
parameters). Method lookup automatically dereferences a named reference:
`p.add(2)` is equivalent to `p.*.add(2)`. This also works for readonly and
by-value methods; by-value methods snapshot the pointee before explicit arguments.
Field access also automatically dereferences named references: `p.field` and
`p.callback()` are equivalent to `p.*.field` and `p.*.callback()`. Callable fields
receive no implicit receiver. Nested fields, assignments, compound assignments
and `@clear(p.items)` follow the same rule; writes require a mutable pointee
(`&mut T`), not a mutable reference binding. Explicit `.*` remains valid.
Field reads retain ordinary value-copy semantics, and assignment targets/callees
are selected before RHS/argument effects. `@TypeOf` checks these accesses without
executing them. This does not extend autodereferencing to bare reference operands
of indexing, iteration, `@len` or `@clear`; use `p.*` for those.
`&mut SelfType` requires mutable storage; `&SelfType` also permits immutable local
owners. Nested field receivers such as `outer.counter.add(2)` and
`items[index].counter.add(2)` borrow the selected field without copying the
aggregate. Root binding mutability or array capability controls writability.
Globals, temporaries and reborrows through references remain unsupported. The
whole root stays borrowed: unrelated sibling stores may also conflict. This does
not introduce field splitting, general reborrowing or escaping references.
Static `Counter.add(&c, 2)` and forwarding compatible references remain supported.

The receiver target is selected once **before** explicit arguments, left to right.
Rebinding a reference during a later argument does not redirect the pending call;
array indices also evaluate once. The loan stays live through arguments and the
call: conflicting reads, writes, aliases or invalidation reject, including
`c.add(c.value)`. Read the amount into an independent local before the call instead.
By-value methods retain their prior snapshot semantics. Callable fields keep
precedence and receive no implicit receiver. Bare `c.add` is not a bound method.

Generic containers can use `let Self = @This()` with `self: &mut Self`; method-local
backtick inference and static/instance specialization retain exact types. Imported
calls require public declarations **and** public methods; aliases do not bypass
visibility. `@TypeOf(c.add(...))` validates receiver type, mutability and place,
but creates no runtime loan, call, mutation or capture.
See [tests/mutable-methods.nov](tests/mutable-methods.nov) for a runnable
regression and seven tests covering snapshots, forwarding, array elements, generic
inference, type queries and callable fields. Run with `nov run` or `nov test`,
using `--debug` or `--release`.

#### Executable anonymous structs

`.[a = 1, label = "a"]` constructs an anonymous named struct; `.[1, "a"]`
constructs an anonymous positional struct. `.[1, 2]` is also a positional struct,
not an array: arrays retain `[1, 2]`. Named and positional entries cannot mix.
Bare same-name fields have no dot: `Rectangle.[width, height]` and
`let p: Rectangle = .[width, height]` read scoped values. Without a named expected
type, all-bare `.[x, y]` is positional; an explicit assignment makes bare entries
named shorthand, as in `.[a = 1, width]`. Old `Rectangle.[.width]` is rejected.
Enum literals in positional values and union payloads keep their dots.
Named fields use `value.a`; positional fields use zero-based numbered access:

```nov
let pair = .[1, "a"]
@println(pair.0, pair.1)
let mut value = .[1, "a"]
value.0 = 2
```

Selectors must be canonical nonnegative decimal positions (`.0`, `.1`, etc.),
not expressions, signed values, alternate bases or numbers with separators.
Invalid or out-of-range positions are compile errors in every mode. Numbered
access is only for positional anonymous structs, not named structs, enums,
arrays or strings. `[index]` remains array/string indexing, not tuple indexing.
Nested selectors such as `value.0.1`, callable fields such as `value.0(args)`,
and explicit reference access `reference.*.0` use existing field/call rules.
Writes require a mutable owner and exactly matching field type; nested paths and
array-valued fields retain the current mutation, copy and borrowing contracts.
Ordinary field borrowing includes positional selectors (`&value.0`), using the
same whole-owner lifetime and permission rules as named fields. This adds no
new implicit dereference or destructuring.
`@TypeOf(value.0)` is unevaluated and reports that field's exact type. See
[tests/positional-fields.nov](tests/positional-fields.nov).

Anonymous identity uses the ordered field names and exact canonical field types
(or ordered types for positional values), including across scopes and public
module aliases. Separately inferred values with different field order or widths
have distinct types. A contextual named constructor instead maps entries to the
expected layout regardless of source order (while evaluating in source order); nominal
structs remain distinct from anonymous shapes and from other nominal declarations.
Use `@TypeOf(.[a = 1])` or `@TypeOf(.[1, "a"])` in annotations and module aliases.
Existing shallow array-handle and closure-sharing rules apply to anonymous fields,
including values produced by generic functions and `std.array.map`.

Contextual named constructors such as `let value: Rectangle = .[width = 3]`
retain the expected nominal type and fill its scalar or array literal defaults;
this does not enable computed defaults or arbitrary aggregate constructors. Same-name nominal shorthand
`Rectangle.[width]` uses the same bare-name rule. Anonymous unions and enums remain deferred;
union constructors `U.tag[payload]` and `.tag[]`, array indexing and slicing are
unchanged.

Default output is `.[ a: 1, label: a ]` for named values and `.[1, a]` for positional
values. Canonical type output is `struct{ a: i64, label: str }` and
`struct{ i64, str }` on the 64-bit target. Nominal default output remains
`Rectangle[ width: 3, height: 4 ]` and `Empty[]`, not constructor source syntax.
See [tests/anonymous-structs.nov](tests/anonymous-structs.nov) and
`zig build test-cli-anonymous-structs` for five language tests and CLI coverage
in default/debug/release modes, including public aliases across modules.

#### Broader struct syntax (design, not fully executable)

The following example still includes deferred container constants.
Struct is Nov's equivalent of [Product type](https://en.wikipedia.org/wiki/Product_type).
```nov
let MyStruct = struct {
    name: str,
    x: float = 1.0,
    y: float = 1.0,

    let max = 100.0

    let init: (name: str, x: float, y: float) -> MyStruct = {
        if x > max or y > max {
            @panic()
        }
        return .[ name = name, x = x, y = y ]
    }
}

; create a new MyStruct using its init method
let a = MyStruct.init("", 0, 0)

; create a new MyStruct with the container syntax
; here x and y use the default value specified i.e. 1.0
let b = MyStruct.[ name = "" ]

; same as above except that the type of the initializer is inferred from the type of c
let c: MyStruct = .[ name = "", x = 0, y = 0 ]

; positional anonymous structs, even when all values have the same type
let x = .[ 0, "test" ]
let y = .[ 10, 20, 30 ]

; an array still uses brackets without the leading dot
let z = [ 10, 20, 30 ]
```

### Union

#### Executable tagged unions

Ordinary module declarations such as `let Value = union { number: int, text: str, empty, }`
introduce nominal tagged value types. Separate declarations remain distinct; aliases
preserve identity. The current executable subset supports bool, integer, float, rune, string,
void, enum, array, nested union, function/closure, range, and existing acyclic nominal
struct payloads, with no payload defaults. As with structs, integer fields are
checked semantically through 128 bits, while reachable C layouts require
8/16/32/64-bit widths.

- Construct with `Value.number[7]`, or `.number[7]` under an expected union type.
  A payloadless variant uses `Value.empty[]` or contextual `.empty[]`. Payloads
  have exact types and evaluate once. Bare payloads never implicitly become unions.
- Match one union subject with `.number[n] => ...`, `.text[s] => ...`, and
  `.empty => ...`. Brackets bind the payload to one immutable name, private to
  that prong; omit the brackets when the payload is unused, including payloadless
  variants such as `.empty`. Nested payload patterns, reference captures and `_` bindings
  are not implemented. The former `=> |name|` syntax is removed, not an alias.
  Every variant must be covered, or use a final `_`.
  Unknown variants, repeated/covered prongs and missing variants diagnose. See
  [`tests/match-payloads.nov`](tests/match-payloads.nov) for Result/Option,
  nested matches, payload copies and unevaluated query examples.
- Assignment, arguments, returns and control-flow results copy the tag and active
  payload inline and shallowly, sharing direct array handles and array fields;
  strings share immutable descriptors. C emission uses a tag and separate
  zero-initialized payload fields, not an overlapping C union. String owner fields
  are rooted, including across allocations and early returns. Payload extraction
  checks the active tag in all build modes.
- Non-generic union methods and `@[public]` use the same bounded container rules
  as structs, including default `Union.tag[payload]`/`Union.tag` printing and exact
  `@[stringify]` overrides with exact signature `(SelfType) -> str` or
    `(&SelfType) -> str` at any depth.
  Default record payloads flatten their fields into `Union.tag[ field: value, ... ]`;
  a record payload hook instead produces
  `Union.tag[ <custom output> ]`. Visibility is metadata only.
- Record payloads, including nested structs, retain exact nominal identity and value-copy semantics;
  their string fields share immutable storage. Constructors, captures and `.!`
  work with records and aliases. C emits payload record layouts before containing
  unions and roots each nested string owner, with inactive payload fields zeroed.
- Array payloads include nested arrays and arrays of any existing storable element
  type. `Option([]int)`, `Result([]str, E)` and `union { values: [][]int, none, }`
  use ordinary constructors, matches, captures, printing and `.!`. Arrays nested
  inside the active payload share handles; inactive payload fields remain
  zeroed. Immutable strings share backing and
  closure elements share existing environments. Recursive layouts, including
  cycles through array elements, remain rejected. See
  [`tests/union-arrays.nov`](tests/union-arrays.nov).
- Nested union payloads retain exact nominal types, including `Option(Result(T, E))`
  and `Result(Option(T), E)`. Contextual constructors nest, for example
  `.some[.ok[[1, 2]]]` under an expected `Option(Result([]int, str))`.
  Match or propagate one layer at a time; `.!` does not recursively unwrap or
  convert between Option and Result. Shallow copies share array handles through
  active tags only. Active tag chains are validated before cloning or formatting,
  and inactive by-value fields are zeroed.
  Default formatting retains inner union tags (`Outer.inner[Inner.some[...]]`),
  honoring nested `@[stringify]` hooks. Unions may also be stored directly in
  structs; recursive structural type/layout graphs remain unsupported. See
  [`tests/nested-unions.nov`](tests/nested-unions.nov).
- Function and closure payloads retain their exact signatures, including
  `Option((int) -> int)`. Extract with a match or `.!`, then call the resulting
  function. Copies share the closure's environment and mutable cells rather than
  recreating captures; inactive environment slots remain zero. Reference capture
  and escape restrictions are unchanged.
- Range payloads copy start/end/inclusivity by value without allocation. Source
  types name the exact integer endpoint type: `let Interval = ..uint`, followed
  by `Option(Interval)` or `union { interval: Interval, none, }`.
  Inline constructors such as `.interval[0..=3]` are distinguished from string
  slices by the union-variant base; both range endpoints are required.
  Extracted ranges are reusable loop sources under the existing range rules.
- Range payloads print recursively as `start..end` or `start..=end`.
  Functions have no default printed representation. A union containing
  them needs an enclosing valid `@[stringify]` hook, including when its active
  variant is payloadless. Recursive type/signature graphs remain unsupported;
  function-pointer edges do not count as inline storage depth. Structs may also
  hold functions, unions and ranges under the same storage/copy rules. See
  [`tests/value-payloads.nov`](tests/value-payloads.nov).
- Explicit tag enums, reference payloads, variant-pattern
  alternatives, nested destructuring and direct payload field access remain
  unsupported. Union equality compares exact nominal types, then the active tag
  and payload recursively, unless an explicit equality hook overrides it. Union globals support data-only initialization.

The examples below describe broader design, not additional implemented features.

Union is Nov's equivalent of [Sum type](https://en.wikipedia.org/wiki/Tagged_union)
since Nov's executable unions are always tagged. Untagged C unions remain a
proposal; `@[extern]` currently applies only to function declarations.
Thus we can match on an union to find its active field.

See [Result and Option unions](#result-and-option-unions) for an example of generic unions.

The recursive `Tree` below is a historical pointer sketch, not executable syntax
or the accepted safe-reference roadmap. Its `*mut` types and implicit access do
not apply to delivered `&T` / `&mut T` references.

```nov
let NodeKind = enum { empty, node }
let Tree = union(NodeKind) {
    empty,
    node: struct {
        value: int,
        left: *mut Tree,
        right: *mut Tree,
    },

    let sum: (self: *mut Tree) -> int = match self {
        .empty => 0
        .node[n] => n.value + n.left.sum() + n.right.sum()
    }
}
let mut leaf = Tree.empty[]
let a = Tree.node[ .value = 0, .left = &leaf, .right = &leaf ]
let b: Tree = .node[ .value = 0, .left = &leaf, .right = &leaf ]

; we can also create an union without explicit enum
let Number = union {
    raw: int = 0, ; provide a default value for Number.raw
    text: str,

    ;;; Converts a Number to an int
    let toRaw: (self: Number) -> int = {
        match self {
            .raw[raw] => return raw
            .text => ... ; TODO: parseInt
        }
    }

    @[public]
    @[operator(.equal)]
    let eql: (a: Number, b: Number) -> bool = {
        a.toRaw() == b.toRaw()
    }
}

let x = Number.raw[3]
x.text ; runtime error

; Use match to inspect a union tag without invoking its equality hook.
@println(match x {
    .raw => true
    .text => false
}) ; prints true

@println(x == .raw[4]) ; prints false
@println(x == .text["3"]) ; prints true, would have been false if we hadn't overloaded the `==` operator
```

### Generics

#### Executable type-parameterized containers

Named module declarations with explicit `type` parameters and `-> type` can
produce ordinary unions or structs:

```nov
let Result: (T: type, E: type) -> type = union {
    ok: T,
    err: E,
}
let CountResult = Result(uint, str)
```

`Result` is not a reserved builtin: its name and variant declarations are ordinary
Nov source. Calls in type positions instantiate templates. Aliases of templates
and instantiated types work; the same template with identical canonical type
arguments produces the same nominal type. Distinct templates or different type
arguments remain distinct, even with identical layouts. Expansion is bounded at
64 levels, with alias traversal bounded at 128. Only plain named `type` parameters
are supported in this slice, not value parameters, `#type`, general compile-time
execution. Named runtime generic functions use the separate bounded backtick
inference subset described above. Generic container methods
specialize by canonical concrete container type; aliases share specializations and
different type arguments remain isolated. `@This()` and immutable
`let Self = @This()` container aliases refer to that concrete type. Static and
instance calls, callback function values, and recursive/forward/sibling calls use
the ordinary exact typing, evaluation-order, copy and rooting contracts.

Signatures and bodies are checked on demand when a concrete method is referenced,
called, or required for `@[stringify]` conversion. Unused methods do not invalidate an
otherwise valid type instance; requested methods still undergo full checking.
This preserves void-payload Result construction/propagation without permitting
void parameters. Method discovery and specialization are bounded; failed checking
never exposes partial executable IR. Generic struct fields are resolved for each
concrete instance, retaining exact nominal identity. Scalar and array literal
defaults are checked against concrete field types. `values: []T = []` works for
all ordinary storable `T`; this does not enable computed defaults.

```nov
let Box: (T: type) -> type = struct {
    value: T,
    let get: (self: @This()) -> T = self.value
}
let main: () = {
    let boxed = Box(uint).[ value = 42 ]
    @println(boxed.get())
}
```

Generic structs support direct instantiated constructors, aliases/imports, finite
nested instances, field mutation, array elements and Option/Result payloads using
the existing copy/rooting rules. See [tests/generic-structs.nov](tests/generic-structs.nov).
Array-valued fields work in plain and generic acyclic structs, including `value: T`
with an array type argument or `items: []T` with a supported element type. Copies
share array handles; use `@clone` for independent array graphs. Recursive
layouts (also through arrays), general container constants,
value parameters and general compile-time execution remain unsupported.

The following broader stack example remains design-only: `#type` denotes an
accepted explicit compile-time type argument (implementation deferred), distinct from backtick
inferred type variables. General computed defaults and the proposed general-pointer
receiver syntax are not delivered; literal array defaults and bounded `&mut Self`
methods are supported above.
Array fields themselves work. Its historical `*mut` spelling and implicit receiver
accesses are separate from the explicit safe-reference
contract and accepted passing/returning/storing roadmap.

We can generate a type with a function thus creating a generic type.
```nov
let Stack: (T: #type) -> type = struct {
    list: []T = [],

    let Self = @This()

    @[public]
    let push: (self: *mut Self, value: T) = {
        self.list += [value]
    }

    @[public]
    let isEmpty: (self: Self) -> bool = @len(self.list) == 0
}
```

### Result and Option unions

#### Executable Result propagation

[tests/results.nov](tests/results.nov) imports the standard library's ordinary
generic `Result`, handles both variants, and propagates errors with `.!`. It prints:

```text
Doubled: 42
Error: value exceeds 100
```

For a union with exactly `ok` and `err` variants, `value.!` evaluates `value` once.
It yields the `ok` payload on success. On error it constructs the enclosing
function's `err` variant and returns immediately, skipping subsequent effects.
The enclosing result must also have exactly `ok` and `err` variants, and its error
payload type must match exactly; success types may differ. This is a structural
operator rule, not special handling of a type named `Result`. Void payloads work.
Outside propagation, construct returns explicitly with `.ok[value]` or
`.err[error]`; bare payload returns remain type errors.

Option-style `some`/`none` propagation is also supported as described below.
Ordinary generic union methods in the definitions below, including
`unwrapOr`/`unwrapOrElse` and `@This()`, are supported.

#### Executable Option

[`lib/option.nov`](lib/option.nov) defines the ordinary generic `Option(T)` union,
publicly available as `std.Option`. It has `some: T` and payloadless `none` variants.
Use `.some[value]` / `.none[]` under an expected Option type, or qualified
constructors such as `Option(uint).some[21]`. Matches must cover both variants
or include a catchall; `some` can capture its exact payload type.

`Option(T).empty()` is a public `@[default]` factory with signature `() -> Self`,
returning `.none[]`. Thus `@default(std.Option(T))` is `none`, even when `T`
has no default (including `void` or function payloads). This is an ordinary library
factory, not automatic union defaulting; `std.Result` has no automatic default.

`isSome()` / `isNone()` test the active variant and return bool without unwrapping
or inspecting the payload, including for `Option(void)` and `some[false]`.

`unwrapOr(fallback)` returns the payload or an eagerly evaluated fallback argument.
`unwrapOrElse(callback)` returns the payload or calls a zero-argument `() -> T`
callback only for `none`. These are ordinary generic methods, not compiler
special cases. Aliases, value-copy semantics, supported scalar/record payloads,
and void construction/matching follow the existing generic union rules.
`value.!` evaluates an Option-shaped union once, yields its `some` payload, or
constructs and returns `.none[]` from the enclosing Option-shaped result. Both
unions must have exactly `some` and `none` variants, with a void `none` payload;
variant order and nominal name do not matter. The enclosing success type may
differ, including void. Cross-family Option/Result propagation is rejected; no
implicit conversion or ordinary return wrapping is introduced. Later operand,
argument and statement effects are skipped when `none` propagates.

[tests/options.nov](tests/options.nov) uses safe division, propagates from
`Option(uint)` into `Option(str)` with `.!`, and shows that its lazy fallback
runs only for a missing quotient:

```text
Quotient: 21
Using fallback
Missing: 0
```

#### Standard-library foundation

[`lib/result.nov`](lib/result.nov) provides the ordinary generic `Result` definition
with public `isOk`, `isErr`, `map`, `mapErr`, `unwrapOr` and `unwrapOrElse` methods. The predicates
return bool based only on the active tag, including with void payloads.
`unwrapOr` evaluates its fallback
as an ordinary argument even on success. `unwrapOrElse` evaluates the callback
value normally but calls its body only on error. Neither requires a Result builtin.

[`lib/std.nov`](lib/std.nov) publicly re-exports Result from `result.nov`, Option
from `option.nov`, the `array` and `string` helper namespaces, and the `builtin`
namespace containing the public `Operator` enum from `builtin.nov`. Examples use
real imports rather than copied definitions:

```nov
let std = @import("std")
let Result = std.Result
let Option = std.Option
```

The build installs `lib/` at `<prefix>/lib/nov`. The compiler finds `std.nov` relative
to its executable at `../lib/nov`; semantic check, emit-c, build and run accept
`--lib-dir <path>` to override the library root. No implicit working-directory
search or developer-checkout path is used. Tests exercise real library imports,
callbacks and void payloads, plus a relocated executable/library installation.
See [`lib/README.md`](lib/README.md).

#### Container mapping

`Option(T).map` converts a present payload with `(T) -> U`, returning `Option(U)`;
none stays none. `Result(T, E).map` converts only success with `(T) -> U`, returning
`Result(U, E)`. Its `mapErr` converts only error with `(E) -> F`, returning
`Result(T, F)`. The selected callback runs exactly once; the other variant skips
its body and propagates unchanged.

```nov
let std = @import("std")
let number: std.Option(int) = .some[21]
let doubled = number.map((value) { value * 2 })
let result: std.Result(int, str) = .ok[21]
let text = result.map((value) { "value:{value}" })
```

Receiver evaluation precedes eager callback construction, even for a variant that
skips invocation. Ordinary copy semantics and shared capture cells are unchanged;
callback panics are not caught. These are ordinary generic library methods with
inferred callbacks/results, also callable through their container type.

For operations that already return a container, use `andThen` instead of `map`:
`Option(T).andThen` accepts `(T) -> Option(U)` and returns `Option(U)`;
`Result(T, E).andThen` accepts `(T) -> Result(U, E)` and returns `Result(U, E)`.
None/errors propagate without invoking the next operation. Result error types
must match exactly. Unlike mapping, chaining can produce a void success payload
because the callback constructs the whole container. Input `T` remains nonvoid.
Receiver/callback evaluation, copying and panic behavior are otherwise identical.

Mapped types must be existing supported union payloads. Current mapping methods require
nonvoid callback parameters and mapped results. `Result.map` can preserve void
errors; `mapErr` currently requires nonvoid success payloads because void variant
reconstruction requires `[]`, not a payload expression. Other void-container
operations remain available through demand specialization. See
[`tests/container-map.nov`](tests/container-map.nov) and
[`lib/README.md`](lib/README.md#container-mapping) for examples and details.

#### Array helpers

`std.array.flatMap(items: &[T], convert: (T) -> []U) -> []U` flattens callback
arrays by one layer, retaining source and per-result order. It invokes the callback
once per element (never for empty input); empty results contribute no elements.
Arguments are eager and values retain ordinary shared-array handles and
closure environments. Callback failure stops traversal. This ordinary Nov helper
uses existing append behavior, with no new allocation/performance guarantee. See
[`tests/array-flat-map.nov`](tests/array-flat-map.nov).

`std.array.reverse(items: &[T]) -> []T` returns a reversed copy without changing
its input. All storable element types work; nested array handles remain shared,
while immutable strings and closure environments retain their usual sharing.
Empty/singleton inputs work. This is ordinary Nov code using existing indexing and
append, not an in-place operation or new optimization. See
[`tests/array-reverse.nov`](tests/array-reverse.nov).

[`lib/array.nov`](lib/array.nov) provides public ordinary generic functions through
`std.array`:

```nov
let std = @import("std")
let array = std.array

let main: () = {
    let numbers: []int = [1, 2, 3, 4]
    let doubled = array.map(numbers, (value: int) -> int { value * 2 })
    let selected = array.filter(doubled, (value: int) -> bool { value > 4 })
    let total = array.fold(
        selected,
        @as(int, 0),
        (sum: int, value: int) -> int { sum + value }
    )
    @println("Mapped:", doubled[0], doubled[1], doubled[2], doubled[3])
    @println("Filtered:", selected[0], selected[1])
    @println("Folded:", total)
}
```

Output:

```text
Mapped: 2 4 6 8
Filtered: 6 8
Folded: 14
```

Readonly collection inputs use `&[T]`; owned arrays borrow their full contents
at call sites, while slice arguments pass their existing windows without copying.
Returned arrays remain owned. Typed helper aliases must name view parameters;
function/callback signatures stay invariant. Signatures below use `T`/`U` for
inferred backtick type variables:

- `map(items: &[T], convert: (T) -> U) -> []U` converts each element.
- `filter(items: &[T], predicate: (T) -> bool) -> []T` retains matching elements
  in their original order.
- `fold(items: &[T], initial: U, combine: (U, T) -> U) -> U` folds left from the
  seed: `combine(combine(initial, items[0]), items[1])`, and so on.

- `any(items: &[T], predicate: (T) -> bool) -> bool` stops at the first true result.
- `all(items: &[T], predicate: (T) -> bool) -> bool` stops at the first false result.
- `find(items: &[T], predicate: (T) -> bool) -> Option(T)` returns the first match.
- `findLast(items: &[T], predicate: (T) -> bool) -> Option(T)` visits from the end,
  stopping immediately at the last matching element and returning it by value.
- `take(items: &[T], count: uint) -> []T` keeps the first `min(count, @len(items))` elements.
- `drop(items: &[T], count: uint) -> []T` discards those elements, keeping the remainder.
- `findIndex(items: &[T], predicate: (T) -> bool) -> Option(uint)` returns the first
  matching zero-based index; indices use pointer-sized unsigned `uint`.
- `each(items: &[T], action: (T) -> void) -> void` visits every element without
  building a result array. A nonvoid callback is an error, not silently discarded.

- `sort(items: &[T], less: (T, T) -> bool) -> []T` returns an independent stable
  sorted copy, leaving the source unchanged. The comparator is required:
  `less(a, b)` means `a` belongs before `b`; `a < b` gives ascending numeric order
  and `a > b` gives descending order. Supply a consistent strict ordering; elements
  equivalent in both directions retain their original order.

Sort accepts every ordinary storable array element type with a suitable comparator
(fields, lengths, computed keys, etc.). It uses ordinary Nov insertion sort:
O(n²) worst-case comparisons/shifts, O(n) comparisons for already sorted input,
plus the cost of an explicit graph clone for independent working storage.
Input is visited left-to-right; each item
is compared against preceding elements right-to-left until a false result. Empty
and singleton arrays invoke no comparator. Arguments evaluate once left-to-right;
sorting clones its input for independent working storage. Comparator effects
must respect active traversal loans; writes to unrelated or cloned objects are
allowed. Cloned nested arrays are detached with alias topology preserved; closure
environments remain shared. Comparator failures/panics propagate normally. No builtin, optimization
or mutable receiver is added. See [`tests/array-sort.nov`](tests/array-sort.nov)
for a runnable ascending/descending/stability regression and nine tests, and
[`lib/README.md`](lib/README.md#array-helpers) for commands.

For the other helpers, callbacks run once per visited element in source order (reverse source order for
`findLast`), and never run for empty input. Empty map/filter/take/drop results are
empty arrays; empty fold returns the seed; empty `any` is false and empty `all` is
true. All searches return `.none[]` when
nothing matches. Callee and argument expressions still evaluate eagerly in normal
left-to-right call order, including callback construction on empty input.

```nov
let found = array.find([1, 2, 3], (x) { x > 1 })
let hasEven = array.any([1, 2, 3], (x) { x % 2 == 0 })
array.each([1, 2, 3], (x) { @println(x) })
```

`find` and `findLast` require an element type supported as an `Option` payload: bool, integers,
floats, runes, strings, enums and supported acyclic records (including array
fields), arrays (including nested arrays), unions, functions/closures and ranges.
Thus all helpers accept all supported storable array element types. `find` and
`findLast` return values, not references to source storage.
See [`tests/array-search.nov`](tests/array-search.nov) for a runnable regression
and seven tests.

Ordinary functions, capturing closures and inferred generic closures/local generic
functions are supported within the bounded inference rules. Typed inputs and seeds
(as above, or with `@as`) supply exact constraints before integer
fallback; there are no implicit conversions, and remaining ambiguity is an error.

Normal by-value transfers share array handles through nested arrays, shallow
inline structs and active union payloads; immutable strings share descriptors.
Function/closure copies share their capture environments and mutable cells, not
recaptured values. Readonly helper traversals reject actual source writes while
allowing callbacks that write cloned or unrelated arrays. Callback
failures and panics propagate normally; the helpers do not catch errors or panics.

`take` and `drop` preserve source order without mutating the source. Zero count
returns an empty `take` and a fresh outer `drop`; counts at or above the
length return a fresh outer `take` and an empty `drop`. Empty input
always returns empty arrays. Counts accept the full `uint` range, including its
maximum, without signed conversion. Selected elements copy shallowly, sharing
nested array handles, strings and closure environments. See
[`tests/array-selection.nov`](tests/array-selection.nov) for a runnable
regression and eight tests.

Map/filter/take/drop currently build results by repeated append, which can be quadratic;
ordinary array transfers only copy handles. Further optimization remains **PAUSED**.
[`tests/array-helpers.nov`](tests/array-helpers.nov) contains a runnable
regression and six tests covering callbacks, ordering, empty inputs, folds,
shared values, closure environments and argument evaluation.

#### Executable imports

- Immutable, unannotated top-level imports support namespace bindings such as
  `let ns = @import("literal")` and direct member aliases such as
  `let Result = @import("result.nov").Result`, including qualified member chains.
  `"std"` names the installed entry module; explicit relative paths must end in
  `.nov` and resolve against the importing source directory. Computed, interpolated,
  local/runtime, mutable, annotated, absolute-path and other named imports diagnose.
- Imports do not inject bare names. Namespace aliases, qualified declarations and
  explicit re-exports work. Supported ordinary functions, constants, nominal types,
  aliases and generic union templates/methods retain their defining scope.
- Canonical paths cache each source once, including repeated/diamond imports.
  Independently declared types in different files remain nominally distinct;
  aliases and generic arguments preserve canonical identity across import paths.
  Cyclic module imports, including self-imports, are supported: importing a
  namespace does not initialize or evaluate its declarations. Internal stdlib
  modules may import `"std"` through the configured library root or `"std.nov"`
  relatively, even when that entry module re-exports them. Actual circular value,
  type-alias and by-value layout dependencies still diagnose, as does excessive
  import depth along newly discovered sources.
- Each file retains its own AST and source-qualified locations. One semantic
  worklist and shared IR pools cover the compilation; diagnostics and related
  notes can refer to different files. IR owns names/layouts/body storage and source
  bounds independently of source ASTs. Imported declarations are not simulated by
  concatenation, source-name rewriting or special Result handling.
- Only the root source's `main` is an entrypoint. Imported same-named functions
  cannot collide or become the entrypoint. Build output cannot overwrite any loaded
  source, including imported/library files or their resolved symlink targets.
- Declarations and methods are file-private by default. Both named and explicit
  file imports expose only `@[public]` declarations. Aliases and re-exports cannot
  bypass access checks. A public local alias may intentionally expose a private
  type, but its unmarked methods remain file-private. Public exports do not define
  a C ABI.
- Plain `check` remains syntax-only for its input files; `check --semantic`, emit-c,
  build and run load the import graph. Formatting preserves import literals and
  does not load imports. General runtime module initializers, wildcard injection,
  arbitrary package search and broader visibility/resource policies remain deferred.

`tests/error.nov` now uses `.!` and explicit Result returns, with its alternative
implementations commented out. It is still a filesystem design example, not an
executable program: the filesystem library and its resource semantics remain future
work. Imports are implemented. Instance calls support exact by-value and bounded reference receivers. Nominal enum error kinds and exhaustive enum matches are implemented. Record payloads and record interpolation are implemented;
terminal `@panic` follows the `@[noreturn]` void-function contract described below.

[tests/structured-errors.nov](tests/structured-errors.nov) is a runnable
in-memory regression with records on both sides of Result, `.!` propagation into a
different success type, and captured error interpolation. It prints:

```text
readme: 42 bytes
Error: missing: entry not found
```

```nov
@[public]
let Result: (T: type, E: type) -> type = union {
    ok: T,
    err: E,

    let Self = @This() ; see #Builtins

    @[public]
    let unwrapOr: (self: Self, fallback: T) -> T = match self {
        .ok[value] => value ; bind the payload and return it
        .err => fallback
    }

    ; here unwrapOrElse takes a function and not a value so the fallback is
    ; only evaluated when needed
    @[public]
    let unwrapOrElse: (self: Self, fallback: (E) -> T) -> T = match self {
        .ok[value] => value
        .err[err] => fallback(err)
    }
}

let MyResult = Result(int, str)
let my_value = MyResult.ok[0]
let my_err: MyResult = .err["my error string"]

; error handling
let file = match File.open("file.txt") {
    .ok[f] => f
    .err[err] => match err.kind {
        .not_found => {
            ; do something
        }
        _ => return err ; return early with the error
    }
}
; .! unwrap and returns the err if there is any
let file = File.open("file.txt").!
```

```nov
let Option: (T: type) -> type = union {
    some: T,
    none,

    @[public]
    let unwrapOrElse: (self: @This(), fallback: () -> T) -> T = {
        match self {
            .some[value] => value
            .none => fallback()
        }
    }
}

let x = 5
let y = Option(int).some[5]
let sum = x + y.unwrapOrElse(0)

let MyOption = Option(float)
let a = MyOption.some[1.0]
let b = MyOption.none[]
let prod = a.! * b.! ; will return .none to the calling function since b is .none
```

## Arrays

### Executable array subset

**Production shared arrays:** explicit `[]mut T` (writable) and `[]T`
(readonly) annotations have distinct type metadata. `BodyChecker` and
`GenericFunctions` accept writable-to-readonly conversion of a top-level array
value with the **same exact element type**, including parameters, returns,
local bindings, constructor field values and `@as([]T, value)`. The conversion
lowers through `Ir.array_readonly` without copying storage or allocating;
ordinary surrounding value transfers share the same array object.
Readonly-to-writable conversion is rejected. Nested element types and function
parameter/result signatures remain invariant: this is not recursive covariance
or callback variance. A bare generic `T` captures the whole exact type, including
its capability, while a `[]T` pattern can accept a writable outer handle and
produce a readonly result. `@TypeOf` checks these rules without running effects.

```nov
let first: (items: []int) -> int = items[0]
let writable: []mut int = @clone([1, 2])
let readonly: []int = writable
; first(writable) and @as([]int, writable) are valid top-level weakening.
```

Array access and binding mutability are separate. `[]T` permits reads; `[]mut T`
permits element writes, append and clear, even through an immutable binding or
parameter. `let mut` permits rebinding. Thus `let mut a: []T` may replace its handle
but not mutate its elements; `let a: []mut T` may mutate elements but not replace
its handle. Array-valued fields follow their own capabilities; replacing a field
still requires a writable record owner.

Without an annotation, `let a = [1]` infers `[]int`, while `let mut a = [1]`
infers `[]mut int`. An existing readonly source cannot become writable through
`let mut b = a`; use `let mut b = @clone(a)`. Explicit types can preserve writable
access in an immutable binding. Element-reference mutability follows the array
capability; a reference to the handle itself follows binding mutability.

Emitted arrays use one-word handles to stable GC-managed objects, including
fresh empty-array identities. Assignments, arguments, returns, control-flow results
and captures share those handles; structs/unions copy inline and shallowly with
shared array fields. `=` only rebinds a handle; element stores, `+=` and `@clear`
mutate the shared object. `+` creates a fresh outer object with shallow children.
Use `@clone` to detach an array graph while preserving its internal alias topology.

Whole-program static alias/borrow proof runs after all bodies are available and
reports source-qualified diagnostics. Readonly value traversals protect their
sources; reference iteration enforces the array's access permissions. Callback
writers to cloned or unrelated objects are allowed, but actual source writes
are rejected. Implicit formatting, equality and extrema hooks also protect
traversals; nested unknown hooks remain conservative. No runtime borrow checks
or copy-on-write are implied.

[`tests/array-capabilities.nov`](tests/array-capabilities.nov) and
`zig build test-cli-array-capabilities` cover formatting, semantic analysis,
C emission, actual Nov tests in default/debug/release (including relocated
installs), reverse/nested conversions, exact generics and callback invariance.
The gate also checks capability inference, immutable writable handles, readonly
parameters, mixed-capability conditionals and mutation rejection.

Growable `[]T` arrays support every existing storable runtime type: `bool`,
`rune`, integers, immutable `str`, nominal enums, finite acyclic records and
existing tagged unions, function values (including closures), nested arrays, and
integer range values. `void` and compile-time `type` are not storable;
`f32`/`f64` are storable. Semantic integer types extend through 128 bits, but
reachable C layouts, including nested elements and function signatures, still
require 8/16/32/64-bit widths (native `int/uint` retain their pointer-width rules).
Existing annotation syntax applies in bodies and signatures, including `[]..T`
for arrays of integer ranges. Literals use an
expected array type when available; otherwise, a known supported element type
determines the exact element type for the whole literal, even when it
appears after untyped integer literals. For example, `[true, false]` infers
`[]bool`, and `[0, typed_integer]` infers that integer's array type before fallback.
Otherwise `[1, 2]` infers `[]int`, recursively including nested arrays such as
`[[1], [2]]` as `[][]int`. Empty `[]` still needs an element type. Type inference does not evaluate elements: evaluation remains once,
left-to-right. Array-valued parameters, locals, calls and other already typed
expressions can initialize inferred locals without changing sharing semantics. See [tests/arrays.nov](tests/arrays.nov):

```nov
let main: () -> void = {
    let mut values: []mut int = [1, 2, 3]
    let original: []int = values
    values[-1] = 30
    values += values
    @println(original[-1], values[-1], @len(values)) ; 30 30 6
    values = []
}
```

- Array assignment, local initialization, by-value arguments, returns and captures
  **share the array object**, including array fields inside shallow inline structs
  and active union payloads. Strings share immutable descriptors and function values
  share closure environments/captured cells. Scalars, enums and ranges copy by value.
  Reference payloads remain unsupported. `[]T` is readonly through that handle,
  not a promise that no writable alias exists. `[]mut T` permits object mutation
  even through an immutable binding or parameter; `let mut` controls rebinding only.
- `@len(values)` returns the array element count as native (pointer-sized) `uint`.
  The builtin accepts exactly one array, string or finite bounded integer range expression, evaluated once;
  for a string it returns the Unicode scalar count, not bytes or grapheme clusters.
  For a range it returns the finite cardinality (see [Range](#range)).
  The synthetic array/string `.len` properties are removed; use `@len(...)` instead.
  It does not use record fields or user-defined length protocols. Internal capacity
  is also pointer-sized `uint`, but is not a source-level field. Indices have native `int` type, with
  `-1` denoting the last element and `-len` the first. Every out-of-bounds access
  (including empty arrays and minimum native `int`) panics with
  `panic: array index out of bounds`, exit 1, identically in debug and release.
- `left + right` concatenates arrays of the same exact element type into an
  independent outer object, without mutating either operand. Elements copy shallowly,
  so nested array handles, immutable strings and closure environments remain shared.
    Operands evaluate once, left to right, with the left value
  snapshotted before RHS effects. Empty literals use sibling/result context:
  `let bytes: []u8 = [] + [1] + [2]`. Two untyped empty arrays remain ambiguous.
  Generic functions, callbacks, `@TypeOf` and data-only global initializers support
  the operator. It uses the existing allocating append implementation, not in-place
  capacity reuse. See [`tests/array-concat.nov`](tests/array-concat.nov).
- Plain `values[index] = element`, integer element `+=`, `-=`, `*=`, `/=`, `%=`
  and `values += other_array` require a supported array base (a direct array local or
  a supported nested struct field path) with writable array capability.
  Binding mutability is needed only for handle replacement, not object mutation.
  Whole nested-array elements may be replaced, but direct chained writes such as
  `rows[i][j] = value`, `items[i].field` writes and arbitrary computed-base writes
  remain unsupported. Copy an element into a mutable local and assign it back,
  or use an existing scoped element loan.
  Element compound assignments use the existing wrapping arithmetic and guarded
  division/remainder rules; bool compounds are unsupported. Append accepts the
  same array type and self-append is safe. All assignments return `void`.
- Evaluation is once, left-to-right: callee before arguments, literal elements in
  order, indexing base before index. Updates capture the target array object before
  index/RHS effects; rebinding the source variable does not redirect the update.
  Indexed compounds evaluate the index once and read/bounds-check the old element
  **before** the RHS. Plain replacement checks bounds at its final update.
  The update mutates the captured object, not the current variable or field handle.
  A `return`, `break` or `continue` during index/RHS evaluation skips the pending
  update; effects already performed remain visible.

  ```nov
  let mut a: []mut int = [10, 20]
  let original: []int = a
  a[-1] += {a = [99]
      3}
  @println(a[0], original[-1], @len(a)) ; 99 23 1
  ```
- **Tracked cost — broader optimization deferred.** Ordinary handle transfers
  do not recursively copy. Explicit graph cloning can still be expensive;
  readonly slices borrow without copying elements. Append currently allocates fresh backing in the same stable
  object; capacity reuse and amortized constant-time growth are not promised.
  COW is a deferred **unaccepted proposal**; stack promotion, `Seq`, `@move`,
  truncation, mutable views and escaping views remain deferred. Compiler roots may retain
  temporary objects until instruction-slot reuse or function return.
- Ordinary array copies share element storage. Record elements copy inline and
  shallowly, including shared nested array handles and immutable strings. Indexing
  returns a value, not an element reference. To edit a record element, copy it to a
  mutable local and assign it back, or use the checked local borrowing form below.
  Direct `items[index].field` mutation remains unsupported.
- String membership compares exact UTF-8 bytes/length, including embedded NUL, not
  owner identity. Enum elements support exact nominal equality and membership.
  Nested arrays, records and unions support recursive structural equality and
  membership when their contents are comparable; nominal equality hooks apply
  recursively. Functions, references and ranges have no default equality. Float
  elements support IEEE equality/membership and indexed `+= -= *= /=`;
  `%=` remains integer-only and string indexed `+=` is not added.
- Managed backing allocations own repeated element descriptors and expanded pointer
  maps, tracing actual string-owner and array-backing fields across the entire
  zero-initialized capacity. Record layout dependencies precede array descriptors. Map storage costs
  capacity times managed owner fields; GC never traces static byte pointers.
  See [tests/managed-arrays.nov](tests/managed-arrays.nov).
- `@clear(values)` empties a writable array place and returns `void`. Direct
  local/global arrays, struct fields and explicit mutable reference pointees
  (`@clear(p.*)` or `@clear(self.items)`) retain their backing storage and capacity
  without allocating. Removed elements stop retaining managed children; all aliases
  observe the empty object. Readonly array handles, unsupported temporary places,
  strings, bare references and conflicting live loans are rejected. Indexed nested
  arrays clear the evaluated child object, not a detached copy, including
  `@clear(p.rows[i])` through a record reference. The outer handle is retained
  before index evaluation, then the child is selected. Clearing a field directly
  on an indexed element remains unsupported.
  `@TypeOf(@clear(place))` validates the place without executing the mutation or index.
  See [`tests/array-clear.nov`](tests/array-clear.nov).
- Retaining capacity does not yet make `+=` reuse it: append still allocates fresh
  backing. Truncation, capacity APIs and initialization on length growth remain
  deferred. `@len(values)` is not assignable; `values = []` rebinds a mutable array
  to an empty value rather than retaining its buffer. Array equality compares
  lengths and then elements recursively. Slicing returns readonly borrowed views
  (see [Slice](#slice)); mutable/escaping views, pointer elements, escaping references
  and capacity APIs remain unsupported. Array globals support data-only initialization. Bounded value/reference iteration is
  supported (see [Loop](#loop)). The formatter supports
  the array syntax described above without extending these semantics.
  Arrays print/interpolate as `[a, b]` when their elements are recursively
  printable, honoring exact nominal `@[stringify]` converters once in index/traversal order.
  Ranges print their numeric bounds; functions/closures have no default
  representation. Aggregates containing functions need a valid enclosing hook
  that stops recursion before them.
  Malformed/inaccessible nested hooks reject rather than falling back.
  See [`tests/storable-arrays.nov`](tests/storable-arrays.nov) for the
  expanded element matrix.

### Local static borrowing

Explicit local references support every currently implemented non-void runtime
value type: bool, integer, float, rune, string, enum, struct, union, array, range
and function values. Borrow a local with `let p = &a`, or a supported local-array
element with `let p = &items[index]`.

`&T` is a readonly reference; `&mut T` permits pointee mutation. The readonly
spelling is **not** `&const T`. For a whole local, `&a` infers `&mut T` if and
only if binding `a` is mutable; an array-element loan instead follows `[]mut T`
versus `[]T` access. Otherwise the reference is readonly. An explicit `&T` annotation can downgrade
a borrow of a mutable owner to readonly. It cannot upgrade an immutable owner
to `&mut T`.

Binding mutability is independent of pointee mutability. `let p = &a` fixes the
reference binding, but `p.* = value` is allowed when its type is `&mut T`.
`let mut p = &a` permits rebinding with `p = &b`; the reference type must remain
exactly the same (same child type and readonly/mutable capability). An explicit
readonly annotation continues to apply on rebinding.

```nov
let mut a: u8 = 1
let mut b: u8 = 2
let p = &a                 ; inferred &mut u8; p cannot be rebound
p.* += 1
@println(a)               ; 2; access resumes after p's last use
let readonly: &u8 = &a    ; explicit downgrade
@println(readonly.*)      ; 2
let mut selected = &a
selected.* = 3
selected = &b             ; rebinding, still &mut u8
selected.* = 4
@println(a, b)            ; 3 4
```

References never implicitly dereference. **All pointee reads and writes use
`.*`**: `p.*`, `p.* = value`, `p.* += value`, `p.*[i]`, `p.*.field`, and
`p.*()` for a function value. `p = value` does not write the pointee. Supported
operations are the ordinary ones for the child type, including string `+=`, array
append/index updates, record field updates, range replacement and function-value
calls/replacement. Exact typing and arithmetic rules do not change. Compounds
capture the current target and read its old value before RHS evaluation; a
terminal RHS skips the pending store. For example:

```nov
p.* += {
    p = &b
    1
}
```

This updates the old pointee, not `b`, and leaves `p` bound to `b` afterward.

`let copy = p.*`, arguments such as `consume(p.*)`, returns of `p.*`, and explicit
by-value method receivers such as `p.*.method()` use existing value-copy rules:
arrays share object handles, records copy inline and shallowly, immutable
strings share descriptors, and function/closure copies share their environments. They do not
copy or escape the reference capability. Reference-receiver calls through `p.*`
use the call-scoped rules above.
Bare `p` is not an ordinary value read: `consume(p)` is supported only when the
formal parameter is a compatible reference. `let q = p`, `return p`, storing `p`
in an aggregate and capturing `p` in a closure are currently rejected. Reborrows
such as `&p` and `&p.*` are unsupported. `@TypeOf(p)` is the bounded compile-time
exception: it inspects the reference descriptor and prints names such as `&u8`
or `&mut u8`; `@TypeOf(p.*)` reports the pointee type without dereferencing it
(see [Type Queries](#type-queries)).

#### Reference parameters

Functions, callbacks, closures, inferred generic functions and methods may accept
`&T` / `&mut T` parameters; function pipes support reference arguments too. Pass an
existing reference as `f(p)`, or borrow directly with `f(&local)`,
`f(&array[index])`, `f(&local.inner.field)` or `f(&array[index].field)`.
No explicit dereference is needed to pass the reference;
`f(p.*)` instead passes a child value under the ordinary copy rules.

```nov
let read: (p: &int) -> int = p.*
let add: (p: &mut int, amount: int) = { p.* += amount }
let forward: (p: &mut int) = { add(p, 1) }

let main: () = {
    let mut a: int = 1
    let mut b: int = 10
    let mut p = &a
    add(p, {
        p = &b
        4
    })                    ; snapshots &a before rebinding; a becomes 5
    forward(p)            ; b becomes 11
    @println(read(p))     ; mutable argument weakens to readonly
    let mut items: []mut int = [2, 3]
    add(&items[0], 1)
    @println(&items[0] |> read)
}
```

A mutable reference argument may weaken to readonly for the same exact child
type, never the reverse. This is an argument-position rule only: function types
remain invariant, including callback types. Formal reference bindings are
immutable and cannot rebind (`p = &other` rejects), but `p.*` writes work for
`&mut T`. A callee may forward its parameter to another compatible reference
parameter; it cannot copy/alias it into an ordinary binding, capture, reborrow,
return or store it. Methods may declare exact reference receivers; instance calls
supply a bounded call-scoped borrow as described under
[mutable method receivers](#mutable-method-receivers).

Callee and argument expressions retain ordinary eager evaluation order. Each
reference argument snapshots its target before later arguments execute. Thus
the `add` call above updates the old target, not `b`. The caller keeps the
captured target's loan and managed-owner roots live throughout the remaining
argument evaluation and the call, including nested forwarding. Unsafe owner
replacement, resizing or other conflicting access in later arguments rejects.
Multiple readonly reference arguments may alias: `f(p, p)` and `f(&a, &a)`
are allowed when both parameters are readonly. Any overlapping mutable argument
rejects. Array-element loans protect the whole array; different indices do not
establish disjointness. Whole-program alias/call-effect
proof checks bodies after lowering; cloned/unrelated writers are allowed and true
source writes reject. Nested unknown hooks and unresolved effects remain conservative;
acceptance of every safe call is not promised.

See [tests/reference-parameters.nov](tests/reference-parameters.nov).

#### Local rebinding and lifetime checks

Mutable reference bindings can rebind across `if`, `match`, short-circuit
expressions, nested blocks and loops, including loop conditions, continuation and
exhaustion paths. At CFG joins the static proof merges possible targets; slot
kills and non-lexical (NLL) snapshot liveness track which loans remain live.
Conflicting owner reads, writes or storage invalidation are blocked if any
possible live alias targets that owner. Readonly loans may overlap other reads;
mutable loans require exclusive access.

Every newly borrowed owner's storage must be in the same or an outer lexical
scope relative to the reference binding. Assigning `pOuter = &inner` from an
inner scope is rejected even if `pOuter` is unused afterward. This storage-lifetime
rule is independent of last-use liveness. The static proof may still overreject target-sensitive iteration; it does not
prove every correlation between a loop path and a reference's current target.

The checker reports `immutable_assignment` for rebinding a fixed binding or
writing through a readonly reference, and `expression_type_mismatch` for an
incompatible reference annotation. Unsupported access/rebinding forms use
`unsupported_borrow`; forbidden reference types in storage/results use
`borrow_escape`; conflicting owner access uses `borrow_conflict`.

Borrow creation itself does not clone or allocate its target. Local reference
handles lower to typed C pointers. Unit-typed IR `reference_parameter` and
`reference_argument` capabilities carry reference descriptors without becoming
ordinary first-class reference values. Generated internal Nov C function
prototypes use typed pointers (`const T *` for readonly, `T *` for mutable);
this is not a source-level foreign ABI. `@[extern]` / `@[export]` reference
parameters and results remain forbidden. A load
captures the current runtime target before dereference RHS effects. Ordinary
pointee reads and operations may allocate as usual; no runtime reference-validity
check is added. See [tests/references.nov](tests/references.nov) for explicit
reference syntax and [tests/reference-rebinding.nov](tests/reference-rebinding.nov)
for CFG rebinding.

A direct local binding `let changed = &people[index]` borrows an element without
copying it. All currently supported element types are borrowable. Supported nested
record paths, subrecord replacement, compounds and whole-element replacement use
the actual element, always through `.*`:

```nov
let changed = &people[0]  ; people needs []mut Person access for these writes
changed.*.name.text += " Lovelace"
changed.*.score += 1
; last use of changed ends the borrow
@println(people[0].name.text, people[0].score)
```

- Validity is checked **statically** with control-flow liveness, including branches,
  loop backedges, break/continue, returns and short-circuit paths. While a borrow
  is live, its owner is unavailable for conflicting access. For an array element,
  the borrowed array object is unavailable through any alias for direct reads,
  `@len(value)`, writes, append or conflicting borrows—even of a different index. Access
  resumes after the last possible reference use on the current path. This first
  implementation is conservatively exclusive even for readonly owners; it does
  not implement shared-borrow splitting.
- A compound keeps its captured target's loan live through RHS evaluation and
  final store, even if its reference binding is rebound. Rebinding to a different
  owner can work, but borrowing another element of the same array still conflicts
  with the live compound's whole-owner loan; there is no element disjointness.
  Ordinary rebinding after the last use works. The compiler rejects owner
  replacement inside that RHS. It also reserves the
  owner during borrow-index evaluation: accessing the owner from the index
  expression is conservatively rejected, including read-only access.
- For element borrows, the index evaluates once with native-int negative-index
  rules and ordinary runtime bounds checking. Stable owner slots and normalized
  indices support typed runtime target handles; owner roots keep managed backing
  alive, including for captured target snapshots. There are no runtime generation
  or reference-invalidation checks, and no interior pointer is traced by GC.
- Reference capabilities may be passed to compatible reference parameters, but
  cannot be ordinarily copied, returned, stored or captured; CFG rebinding and
  call-scoped forwarding do not enable reference escape. Ordinary
  copied pointee values may be returned, passed or stored. Void has no borrowable
  storage. Nonlocal sources, reborrows, temporary owners and general pointer APIs
  remain unsupported. Ordinary struct field paths may be borrowed as
  `&record.field`, `&record.inner.field` or `&array[index].field`, including
  positional fields and fields whose value is an array handle. The whole owner
  remains protected; no disjoint-field proof is inferred. Union payload paths and
  borrowing an element through a struct field (`&record.field[index]`) remain
  unsupported. Existing record references support array-field replacement/append,
  indexed object updates and child clear, as well as ordinary shallow value reads.
  These object updates retain the selected array handle; they introduce no new
  field or element reference. Nested-array elements can use existing scoped element
  loans for replacement/append and supported indexed updates. Stable owner slots
  preserve scoped nested-array replacement; this adds no chained borrow syntax,
  reborrows or direct/computed indexed-write forms.
- Array snapshots retain object handles, not independent backing. Alias-aware
  static proof rejects conflicting access through any alias during a live loan.
  Borrowed writes are visible through shared handles after the loan ends; use
  `@clone` for independence. Element access uses explicit `changed.*`.

**Accepted roadmap:** passing references is delivered under the call-scoped
parameter rules above. Returning and storing references remain **not implemented**,
as do ordinary reference copying, capture and reborrowing. Escaping references
require lifetimes/referent tracking, GC retention of managed referents for the entire reference lifetime, and static
prevention or safe invalidation of references when storage changes. No dangling
references may be exposed. This is an accepted implementation direction, not just
a speculative pointer proposal, and does not make reference escape executable
today. Manual memory management, pointer arithmetic, null references and unsafe
dereference are not part of this reference contract. Broader pointer proposals
below remain distinct future design material.

The broader examples below describe future syntax as well as implemented syntax;
bare integer elements now default to `int`, and bounded [`@TypeOf`](#type-queries) is
implemented, but array truncation and the broader pointer/functional forms shown
there are **not** executable features of this subset. Array printing is implemented for recursively printable elements.

Array literals are comma-separated, may span multiple lines, and may have a
trailing comma.

```nov
let mut my_array = [1, 2, 3]
@TypeOf(my_array) ; returns []mut int
; @len returns the array element count
@len(my_array) == 3 ; true
my_array[0] == 1 ; true
my_array[-1] == 3 ; true
; append an element
my_array += [5]
my_array |> @println ; prints [1, 2, 3, 5]
; append multiple elements
my_array += [1, 1, 7]
my_array |> @println ; prints [1, 2, 3, 5, 1, 1, 7]
my_array = []
@TypeOf(my_array) ; still returns []mut int
; check if an element is in the array
6 in my_array ; false

let my_array_of_array = [["Hello", "World!"], ["Bonjour", "Monde!"]]
@TypeOf(my_array_of_array) ; returns [][]str

; explicit local readonly reference; the immutable owner infers this same type
let arr_arr: &[][]str = &my_array_of_array
@len(arr_arr.*) == 2 ; true

; this reads a shared array handle, not a copy of the reference capability
let arr_copy = arr_arr.*

; rejected: an immutable owner cannot provide a mutable pointee
; let arr_error: &mut [][]str = &my_array_of_array

; imperative way of printing an array through an explicit dereference
loop arr in arr_arr.* {
    loop w in arr {
        @print(w + " ")
    }
    @println()
}

```

Use ordinary function expressions with `std.array` helpers for higher-order
traversal; closures do not use pipe-delimited parameters:

```nov
std.array.each(arr_arr.*, (arr) {
    std.array.each(arr, (word) { @print("{word} ") })
    @println()
})
```

A broader bind operator remains a separate future proposal.

## Slice

Array slicing returns a **readonly borrowed view `&[T]`**, without allocating or
copying elements. It retains the original array object plus an offset and length.
`&[T]` is distinct from owning `[]T` / `[]mut T` and from `&[]T`, which borrows
an array-handle binding. All ordinary storable element types work; child types and
capabilities are preserved exactly. Strings still use
[immutable scalar-offset shared views](#strings).

```nov
let mut items = [1, 2, 3, 4]
let middle: &[int] = items[1..3]
@println(middle) ; [2, 3]
let mut independent = @clone(middle)
independent[0] = 9
@println(items) ; [1, 2, 3, 4]
```

Views support indexing, subslicing, value iteration/zip, `@len`, printing with
nested converters, and explicit `@clone(view)` to an owned array. Readonly array
helpers take `&[T]`; passing an owned array to a view parameter or annotated view
binding borrows its full contents without copying. Function/callback signatures
remain invariant; a callback taking `[]T` is not a callback taking `&[T]`.

Supported forms include `items[start..end]`, `items[..end]`, `items[start..]`
and `items[..]`, with either exclusive `..` or inclusive `..=`:

- Bounds must have exact native signed `int` type. Negative bounds are relative
  to the array length; omitted start is 0 and omitted end is the length.
- For `..=`, an explicit end is normalized first, must be less than the length,
  then becomes an exclusive end by adding 1. An omitted inclusive end means
  through the length, with no extra increment.
- After normalization, `0 <= first <= exclusive_end <= len` is required, without
  clamping. Adjacent reversed inclusive bounds can be empty: `items[2..=1]` is
  empty when those bounds normalize validly. An empty array accepts `empty[..]`
  and `empty[..=]`, but `empty[..=0]` panics.
- Invalid bounds panic with `array slice out of bounds` in every runtime mode.
  Known-data global initializers may consume temporary slices with `@len` or
  `@clone`; a view itself cannot be stored globally. Reached invalid bounds are
  rejected at compile time.

The base handle is evaluated first, then start and end once, left to right.
Rebinding the base variable during bound evaluation cannot redirect the captured
object. Bounds are normalized against that object's length after bound effects;
the readonly loan begins when the view is constructed. `@TypeOf` validates types
without running effects or checking bound values; `@TypeOf(items[..])` is `&[T]`.

A live view prevents mutation/resizing of the whole source object through any
alias, even outside the selected region or for an empty view. Multiple readonly
views may overlap. Loans end at provable last use; a mutable view binding can be
rebound without modifying elements. Rebinding an owning-array variable leaves
existing views attached to its old object. GC roots retain that object; the
compiler never traces an interior pointer as a root.

Initially views are local/call-scoped: returning, capturing, storing in arrays,
structs/unions or globals, reference-to-view construction, and foreign ABI use
reject. `if`, `match`, and loop `break`/`else` expressions may select a view;
continuing paths must produce the same exact view type. An explicit `&[T]`
context can borrow owned-array branch/break values. The selected descriptor keeps
its owner rooted, and all possible source loans remain protected through last use.
Branch operands are live on their incoming paths, not in unchosen siblings.
Mutation, append, `@clear`, reference iteration, and equality on views remain
unsupported. Use
`@clone(view)` for owned storage, mutable elements, or structural comparisons.
Mutable-view construction syntax remains deferred.

```nov
let main: () = {
    let items = [1, 2, 3, 4]
    let half = if @len(items) == 4 { items[..2] } else { items[..] }
    let first = loop {
        break half[..1]
    }
    @println(first) ; [1]
}
```

References require explicit dereferencing, as in `r.*[1..]`. Array literals can
be indexed/sliced directly: `[1, 2][0]` and `[1, 2][..]` both work. The ordinary
`std.array.reduce` traverses `items[1..]` without copying its tail. See
[`tests/array-views.nov`](tests/array-views.nov),
[`tests/array-slices.nov`](tests/array-slices.nov), and
`zig build test-cli-array-views test-cli-array-slices`.

## Range

Bounded integer ranges are reusable values describing ascending iteration:

```nov
let accept: (n: uint) -> void = @println(n)
let main: () = {
    let range = 0..10
    loop i in range {accept(i)}
    loop i in range {accept(i)} ; starts again from 0
    loop i in 0..=10 {accept(i)} ; includes 10
    loop _ in -2..2 {} ; discard the index
}
```

- `start..end` / `start..=end` evaluate `start`, then `end`, exactly once when
  constructing the range. Stored bounds do not change when their source bindings
  change later. Ranges copy by value, require no allocation, and are not consumable
  iterators: each loop starts again from the stored start.
- Each loop evaluates its source range expression once and snapshots both bounds
  and inclusivity. Reassigning a mutable range binding in the body cannot change
  an active loop. Inline bounds use the same construction and snapshot rules.
  The index is not in scope while constructing or selecting the source range.
- The source type `..T` requires an integer endpoint type; inclusivity is part
  of the value, not its type. `@TypeOf(@as(u8, 0)..1)` prints `..u8`, replacing
  the old `range(u8)` spelling. Use aliases such as `let Interval = ..u8`,
  ``..`T`` in generic signatures, and `[]..T` for arrays. Parameters, returns,
  references, struct fields and union payloads follow existing storage rules;
  range globals still require data-only initialization. Locals, copies and
  branch/block/loop results can carry ranges, including mixed inclusive/exclusive
  branches. Arrays can also infer range elements, for example `[0..3, 1..=2]`.
  Bounds and inclusivity copy by value with exact endpoint typing.
- Default printing/interpolation produces `start..end` or `start..=end`, preserving
  exact signed/unsigned numeric bounds, including integer minima and maxima.
  Arrays, records and unions print ranges recursively and honor nested
  `@[stringify]` converters. Range equality and membership remain unsupported;
  no range fields are introduced. Only finite ranges are values; open `start..`
  loop followers are unchanged.
- `@len(range)` returns the finite cardinality as native (pointer-sized) `uint`,
  not the endpoint type. Reversed ranges return 0; otherwise `start..end` counts
  `end - start`, and `start..=end` counts `end - start + 1`. Equal exclusive
  bounds count 0 and equal inclusive bounds count 1. Signed ranges crossing zero
  and full narrow domains are supported: `@len(@as(u8, 0)..=@as(u8, 255))`
  returns 256, without narrowing to `u8`. Counting is O(1) and allocation-free;
  it does not iterate the range.
- A count greater than native `uint` panics with `range length overflow` in
  default, debug and release modes; arithmetic must not wrap or truncate. A
  compile-time-known overflowing global initializer is a compile error instead.
  Finite iteration can still be valid even when its count cannot fit `uint`.
- `@len` evaluates its operand once, including inline endpoints exactly once,
  left to right. Stored, passed and returned ranges keep the same value semantics.
  A generic helper ``let length: (x: `T) -> uint = @len(x)`` accepts arrays,
  strings and finite ranges after instantiation. `@TypeOf(@len(expression))` is
  an unevaluated query yielding `uint`; endpoints are checked but not executed.
  Unbounded `@len(0..)` is rejected, no synthetic `.len` property is restored,
  and reachable 128-bit endpoint types remain unsupported by the backend.
  See [`tests/range-length.nov`](tests/range-length.nov) for executable
  examples and tests, including side effects and generic calls.
- Ordinary range operators bind above assignment and below pipes/other binary
  operators; chaining `a..b..c` is rejected. Existing slice/match syntax is preserved.
- `..` excludes the upper endpoint. `start >= end` is empty; otherwise increment
  by one. `..=` includes the upper endpoint; `start > end` is empty. Both
  forms are finite even at a maximum-integer endpoint: inclusive iteration exits
  after that endpoint without incrementing it, including on body-side `continue`.
- If either bound has a known integer type, use that **exact** type for both
  bounds and the index; no implicit widening or signedness conversion occurs.
  A dynamic signed bound stays signed, even when its runtime value is positive.
- Only when **both** bounds are untyped integer literals (including literal
  brace grouping/negation), use native `uint` if both values are nonnegative,
  including zero; use native `int` if either is negative. Literal decoding checks
  that both fit the selected native type, including negative minima. This is a
  **range-specific default**, distinct from ordinary `int` fallback. Otherwise
  unconstrained numeric-expression bounds use `int`: `1 + 1..3` has `int`
  endpoints. Typed bounds always win first; neither rule involves constant folding.
- The index is immutable and fresh each iteration, and is visible in the body
  and optional continuation. `_` discards it and creates no binding. Existing
  lexical shadowing rules apply.
- Without `else`, range loops yield `void` and reject value breaks. Continuing
  bodies always yield `void`. Body-side `continue` advances (or exhausts at an
  inclusive endpoint); `break` and `return` skip the increment.
- With `else`, normal exhaustion runs the fallback exactly once, including empty
  and reversed ranges. Source `break` (including at MAX) and `return` skip it;
  inclusive endpoint completion, including `continue` at MAX, does not skip it.
  `break value` and continuing fallback results use the same exact contextual or
  bidirectional inference as conditional-loop results, including range values,
  with integer fallback only after those constraints and no widening.
  Arrays share handles at break/fallback and result boundaries; immutable
  strings share rooted storage. Terminal fallback paths contribute no merge value.
- Bounds use the enclosing control scope before the new loop starts. The fallback
  is also outside the completed range's control scope: its `break`/`continue`
  targets an outer loop or diagnoses if none exists. The index is visible in
  the body and continuation, never in either bound or the fallback; body locals
  do not escape into the continuation.

```nov
let contains: (start: uint, end: uint, target: uint) -> bool = loop i in start..end {
    if i == target {break true}
} else {false}
```

See [`tests/range-search.nov`](tests/range-search.nov) for executable
exclusive/inclusive searches and overflow-free MAX exhaustion.

See [`tests/range-values.nov`](tests/range-values.nov) for stored bounds
iterated twice, first to print 0 through 9 and then to compute a sum of 45.

``std.range.toArray(range: ..`T) -> []`T`` materializes a finite range by looping
and appending ordinary value copies. Empty or descending ranges produce `[]`;
inclusive extremes use the existing overflow-safe iteration rules. For example,
`std.range.toArray(@as(u8, 1)..=3)` produces `[1, 2, 3]` of type `[]u8`.
See [`tests/range-types.nov`](tests/range-types.nov) for usage and five tests
covering source types, nested printing, materialization and numeric boundaries.

Iteration loops accept an optional `: continuation` before the body:

```nov
let mut index: int = 0
loop item in items : index += 1 {
    @println(index, item)
}
```

The continuation must yield `void`. It runs after each completed body, including
on body-side `continue` and the final iteration, but not on `break` or `return`.
A `continue` inside the continuation advances to the next iteration rather than
repeating the continuation. The current iteration bindings remain accessible;
body-local declarations do not. Array-owner borrow restrictions also apply in
continuations. These rules cover arrays, Unicode strings, bounded ranges and zip
iteration; empty inputs do not execute the continuation. Open-range overflow is
checked only when another iteration is requested, so an exiting continuation
can stop at the maximum value without overflowing.

Ranges are not membership containers or implementations of a general iterator
protocol. Standalone unbounded ranges, steps/descending iteration, general
iterators, reference iteration over ranges, labels, and value breaks without
`else` remain unsupported. Array/string iteration is
supported separately (see [Loop](#loop)). There is no `for` keyword alias. Header expressions
retain the existing single-newline continuation rules, including after `in` and
`..`/`..=`; the body follows the completed upper-bound expression without a newline.

## Match

The executable subset supports one or more `bool`, integer, `rune`, or string subjects,
scalar literal patterns, `|` alternatives within a positional pattern, and `_`
wildcards. Subjects are evaluated **once, left to right, before selection**.
Prongs are tested in source order and only the first matching body executes.
With multiple subjects, commas separate positional patterns; a single `_`
matches all subjects. A single canonical `bool` subject (including type aliases)
is exhaustive when its patterns cover both `true` and `false`, even without a
final catchall. Alternatives such as `true | false` cover both values; `_` inside
an alternative is universal. Completely covered boolean prongs are rejected,
but partial overlaps retain first-match behavior. Coverage depends on the subject
type, not its runtime or literal value. Integer, rune, string and multi-subject matches
still require a final catchall (`_` or all positional `_`s); general finite-domain
exhaustiveness is not implemented.

```nov
let classify: (n: uint) -> str = match n % 3, n % 5 {
    0, 0 => "FizzBuzz"
    0, _ => "Fizz"
    _, 0 => "Buzz"
    _ => "number"
}
```

Literal patterns use the exact subject type, not an independent default or conversion.
String patterns compare exact UTF-8 bytes, including NUL. Each prong has private
local scope; continuing results have one exact, bidirectionally inferred or
contextual type. Return/break/continue paths do not contribute merge values.
Array/function subjects, enums, captures, range/destructuring/computed patterns,
and general exhaustiveness remain unsupported. Identifier interpolation works in
branch results, including the FizzBuzz fallback `"{n}"`.
The following broader syntax remains a design example, **not executable in full**:

```nov
match 5 {
    0 | 1 | 2 => ... ; use `|` to specify multiple cases
    {0b100 | 0b001} => ... ; wrap your expr in a {} to use `|` bitwise operator
    10..20 => ... ; use `x..y` to match over x to y excluded, [x;y[
    20..=30 => ... ; use `x..=` to match over x to y included, [x;y]
    31 => {} ; {} does nothing, it's a empty block
    _ => {} ; _ corresponds to every other possible values
}
```

## If/Else
```nov
let a = 10
let b = 20
; braces are mandatory, else is optional
if a < b {
    @println("{a} < {b}")
} else if a > b {
    @println("{a} > {b}")
} else {
    @println("{a} == {b}")
}

; all ifs are expressions which means that they all return a value
; the previous if returns `void`
; this one returns a bool
let is_even = if 69 % 2 == 0 {true} else {false}
; another example which returns an Option(int)
let x: Option(int) = if is_even {
    @println("even")
    .some[42]
} else {
    @println("not even")
    .none[]
}
```

## Loop
Condition-based `loop condition { ... }` and unconditional `loop { ... }` support
optional `: continuation` clauses in the parser, semantic checker, C backend and
formatter. Continuing body/continuation paths must yield `void`; unlabeled
`break`/`continue` target the innermost active loop. Conditional loops without `else`
yield `void`; with `else`, condition-false exhaustion (including zero iterations)
yields its result, and `break value` skips `else`. Unconditional loops also support
value breaks, but reject `else`. Results use exact contextual/bidirectional inference.
Unconditional loops without value breaks do not acquire a never type. See the
executable subset above for continuation routing, scopes, copying and result rules.

Two adjacent blocks, `loop { booleanExpression } { body }`, remain a block
condition followed by a body. A newline before the second `{` ends the first
loop rather than continuing it, just as in the existing condition-loop grammar.

```nov
let main: () -> void = {
    let mut remaining: int = 3
    loop {
        if remaining == 0 {break}
        @println(remaining)
        remaining -= 1
    }
}
```

### Array and string iteration

`loop item in items { ... }` evaluates the iterable expression once. For arrays,
`item` is an immutable shallow element value, not an element reference; array-valued
items still share their object handles. The evaluated source object is rooted
once. Whole-program proof rejects writes to that source or protected reachable
arrays, including callback aliases, while allowing writers to cloned or unrelated
objects. Computed and borrowed sources retain once-only evaluation. For strings, `item` is a Unicode scalar
`rune`, not a byte or grapheme. A forward UTF-8 cursor makes the whole traversal
O(n) in the byte length, rather than repeatedly scanning from the start. The
immutable string value is captured once, so rebinding its source local is safe
and does not change the active traversal.

`loop &item in items { ... }` is supported only for an unborrowed local array
owner. The item is a scoped, nonescaping reference represented by a stable owner
and index, not a general pointer. `[]mut T` permits element writes; `[]T`
permits only reads, independently of binding rebinding mutability. The evaluated
array object is exclusively borrowed, even for a readonly item. The traversal
snapshots that object: a callback may safely rebind the original variable without
redirecting borrowed elements, but may not mutate the borrowed object through an alias. Reference
iteration over strings, ranges, temporaries or references (reborrowing) is not
supported. The binding has type `&T` or `&mut T` according to array capability;
read or write the element explicitly with `item.*` (for example `item.* += 1`).
Bare `item` is not an implicit value read and cannot be copied or escape.

Both forms preserve the existing loop control/result rules: normal exhaustion,
including an empty source, runs `else`; `break`/`return` skip it, and `continue`
advances to the next element. With `else`, value breaks and exhaustion results
must match exactly; without `else`, these loops yield `void` and reject value
breaks. The item is scoped to the body, and `else` is outside the completed
loop's control scope. See [`tests/iteration.nov`](tests/iteration.nov).
Readonly array views are value-iteration sources. General iterator protocols,
mutable/reference view iteration and labels remain unsupported. This does not enable arbitrary
library-container iteration.

### Zip iteration and indices

Pair bindings and sources positionally to iterate together:

```nov
loop item, index in items, 0.. {
    @println("{index}: {item}")
}
loop left, right in first, second {
    @println(left, right)
}
```

- Binding and source counts must match. `_` discards a corresponding value.
- Every bounded source must have the **same length**. All sources evaluate once,
  left-to-right, then lengths are checked before the body. Unequal lengths panic
  in every build mode, even if the body would immediately break. Zip never
  silently truncates to the shorter source.
- Arrays count elements, strings count Unicode scalars, and bounded ranges count
  yielded integers (including `..=` endpoints). Reversed ranges are empty.
  Strings keep independent byte cursors, so equal scalar counts need not mean
  equal byte lengths.
- An open `start..` range follows the bounded sources and does not participate in
  length checks. At least one bounded source is required. Open ranges are only
  supported directly in loop headers, not as stored or passed values.
- `0..` produces pointer-sized `uint` indices. Nonnegative literal starts default
  to `uint`, negative literal starts to `int`; typed starts retain their exact
  integer type. Overflow panics if a further value is needed, but completing at
  `MAX` or breaking before another value is needed is valid.
- Sources evaluate outside the new bindings' scope. Bindings are body-local;
  `else` uses the surrounding scope. Existing `break`, `continue`, value-result,
  capture and exhaustion behavior applies to the whole zipped loop.
- Value bindings retain ordinary copy semantics. `&item` may be paired with an
  unborrowed local array owner under existing reference-iteration rules. Multiple
  reference sources require disjoint owners, including readonly ones. Active
  object reservations also reject conflicting mutations in later source expressions.
  Callback effects are checked against object aliases; rebinding a source variable
  does not redirect the snapshotted reference source.

See [`tests/zip-iteration.nov`](tests/zip-iteration.nov) for mixed sources,
Unicode iteration, references, range boundaries and control-flow examples.

The condition/unconditional forms, continuation clauses, conditional `else`,
array/string/zip iteration and integer range examples below are executable within
these limits (see also [Range](#range)).

```nov
; items can be a supported array or a string; type is inferred
; readonly array views also work; general iterators are not supported
loop item in items {}

; n takes values [0;10[
; note than the boundary doesn't need to be literal
; loop n in x..y {} uses the bounds' exact integer type
loop n in 0..10 {}

; n takes values [0;10]
loop n in 0..=10 {}

; zip an array/string with a zero-based uint index
loop item, i in items, 0.. {}

; scoped reference iteration: items must be an unborrowed local array owner
loop &item in items { @println(item.*) }

; use underscore to ignore a value
loop _ in 0..10 {}

; we can also loop on a condition
loop x > 10 {}

; infinite loop
loop {}

; continuation loop (executable with explicit integer context)
let mut i: int = 0
loop i < 100 : i += 2 {}

; else branch
; the else branch is evaluated when the loop is not exited with a break
let rangeHasNumber: (begin: uint, end: uint, number: uint) -> bool = {
    let mut i = begin
    loop i < end : i += 1 {
        if i == number {
            break true
        }
    } else {
        false
    }
}
```

## Break & Continue
Unlabeled `break` and `continue` target the innermost loop, including from nested
blocks, branches and short-circuit expressions. Unconditional loops and conditional
loops with `else`, including bounded ranges and array/string iteration, support
`break value`; conditional, range and array/string loops without `else` support
only bare `break`. A loop's `else` is outside that loop's control scope. With a
continuation clause, body-side `continue` runs the continuation; condition-side
or continuation-side `continue` reevaluates the condition directly. `break` and
`return` skip the continuation. Labels remain unsupported.

## Defer
Not implemented; explicitly postponed separately from the optimization pause.
The approved rules in the current local handoff `PLAN2.md` specify
reverse-order block-exit cleanup on normal completion, return, break, continue
and `.!` propagation (not panic), evaluated against current locals at exit.
Results are saved before cleanup; deferred code must yield `void` and cannot
return, break, continue or propagate with `.!`. GC roots and static borrowing
must be preserved. These are future rules, not executable support.

## In
`value in array` returns `bool`: true if any element equals the value, false
otherwise (including an empty array).
```nov
let nums: []int = [1, 2, 3]
@println(1 in nums) ; true
@println(5 in nums) ; false
```

The executable subset supports membership in `[]T` whenever `T` supports
[value equality](#value-equality): scalars, nominal enums, nested arrays, records
and unions with comparable contents or a valid nominal equality hook. Value and
element types must match exactly; there is no widening or signedness conversion.
A known array element type constrains the left literal; a known typed left value
constrains an array literal, including `[]`. Boolean literals provide a known
`bool` type (`true in [false, true]` works). With no stronger operand context,
`1 in [1, 2]` and `1 in []` use `int` elements. The expected `bool` result does
not itself choose an element type.

Operands evaluate once, left then right. Membership projects its RHS for a readonly
scan rather than cloning existing array storage, including array-valued fields and
permitted readonly borrows. Required snapshots inside effectful computed bases are
preserved; constructing the RHS can still allocate. Equality hooks participate
in static traversal protection: source writes reject, cloned/unrelated writers
are allowed, and nested unknown hooks remain conservative. The scan is a linear
traversal using the same recursive equality and hooks as `==`, stopping at the
first match. Structural comparison itself does not allocate, but user hooks may
allocate or have side effects. The scan neither mutates nor appends. String
elements compare exact bytes, including NUL. Strings as containers are unsupported.
Functions, references and ranges have no default element equality; aggregates
containing noncomparable values need an enclosing nominal equality hook that
stops structural traversal. General iterator protocols remain unsupported.

## Assignment
```nov
let mut a = 3 ; @TypeOf(a) == int
let b = 4 ; @TypeOf(b) == int

let x = y = 3 ; parse error
let x = a += b ; parse error
let x = {y = 3} ; should be fine, @TypeOf(x) == void
let z += 3 ; compile error, expected `=`
```

## Globals

Immutable module bindings infer `bool` from `true`/`false`, `rune` from single-quoted
scalar literals and `str` from plain UTF-8 string literals. Integer literals
and literal negation default to `int`; float literals default to native `float`.
Annotations or `@as` supply context before either fallback:

```nov
let enabled = true
let label = "Count:"
let count = @as(Count, @as(uint, 8))
let Count = uint
let main: () -> void = @println("{label} {count}", enabled)
```

Immutable scalar literals are owned constants, inlined at use sites, not user runtime initialization code.
Forward type aliases work in `@as`; nested ascriptions must have exactly the same
canonical type, including an explicit declaration annotation when present:
`let count: Count = @as(uint, 8)` works, while `let n: uint = @as(int, 1)`
and `@as(int, @as(uint, 1))` are errors, not conversions. Literal
bounds remain exact, including native `int`/`uint`; explicit 128-bit constants
can type-check but retain the C backend's width rejection.

`let count = 8` and `let negative = -8` infer `int`; float literals default to
`float`. Both immutable `let` and mutable `let mut` globals support ordinary
storable types: booleans, runes, integers, floats, strings, enums, structs,
unions (including Option/Result), arrays, concrete functions/closures and ranges.
Existing exact typing, shallow value-transfer rules and C backend width limits apply.
Global `void`, reference storage and borrowing globals are not supported: neither
`&global` nor `&globalArray[index]` is a local borrow, including through imports.

Source initializers must be **compile-time-known data**. Literals, immutable data
dependencies, supported constant operations and aggregate constructors can build
that data. `@default(T)` may supply builtin data or existing declared struct
field defaults, but any reached custom factory call rejects, even if its body
would return constant data. This includes `std.Option`'s `@[default]` factory;
call it in `main` or a function called from it instead. Unevaluated
`@TypeOf(@default(T))` validates without calling the factory.
A function value may be stored without calling it; a closure body may
read mutable globals when invoked later. Initializers cannot call user/runtime
functions or read mutable globals, even if those globals have literal initializers.
This is not arbitrary compile-time execution. Compiler-generated startup code may
allocate known aggregate data while preserving shared-handle transfers; it does not run user initialization
logic. Put runtime initialization in `main` or a function called from it.
Interpolated strings still require a function; plain literals support UTF-8,
escaped braces and embedded NUL.

```nov
let seed = 4
let mut count = seed * 2
let mut values: []mut int = [1, 2]
let read: () -> int = count
let main: () = {
    count += 1
    values[0] = count
    @println(read(), values)
}
```

Globals are file-private by default. Mark a binding `@[public]` to expose it to
importers; a public mutable binding permits qualified writes such as
`state.count = 10` and `state.count += 1`. Struct field paths and supported array
element mutation work on mutable globals, including public imported storage.
Imports resolving to the same source share that storage. Immutable bindings remain
nonassignable. Closures read global storage live at call time, rather than
capturing a snapshot; read a global into an immutable local for a shallow snapshot,
or use `@clone` for independent array storage. None of this enables borrowing globals or extends the existing supported
field/index assignment forms.

See [tests/globals.nov](tests/globals.nov) and its imported
[globals-state.nov](tests/globals-state.nov) for mutation, aggregate copies,
closure live reads and runtime initialization in `main`.
Run `zig build test-cli-globals` for exact-output CLI checks in default, debug and
release modes, plus initializer, visibility, mutability and no-borrow rejection tests.
[tests/type-aliases.nov](tests/type-aliases.nov) also combines scalar constants
with aliases and an exhaustive boolean match.

## Type Aliases

Immutable module declarations can name supported types:

```nov
let Count = uint
let Counts = []Count
let Callback = (Count) -> Count
let NextCount = Count

let increment: (value: NextCount) -> Count = value + 1
let main: () -> void = {
    let values: Counts = [7]
    let callback = @as(Callback, increment)
    @println(callback(values[0]), "{@as(Count, 8)}")
}
```

Aliases are canonical synonyms, **not distinct newtypes**: `Count` and `uint`
match exactly, with the same literal bounds, operations and backend restrictions.
Supported RHS forms are `bool`, `void`, fixed-width integers, `f32`/`f64`, native `int`/`uint`/`float`,
`rune`, `str`, nominal container types, supported array types and function types, including aliases in nested
parameter/result/array-element positions. Bounded [`@TypeOf`](#type-queries)
queries are also supported, including `let Count = @TypeOf(global)`.
Function-type parameters may be unnamed.
`let Callback = (int) -> int` declares a type alias, not a function body.
Function definitions still use explicit signature syntax, such as
`let increment: (value: Count) -> Count = value + 1`; a function-type alias can
annotate a function-valued local or parameter, but does not define parameter names
or introduce a new function-definition shorthand.

Forward references and alias chains are supported. Cycles, including cycles
through function or array components, diagnose with source notes independently
of runtime initializer cycles. Expansion uses an iterative work stack bounded to
128 active alias expansions; explicit type-syntax nesting has its own limit of
128. Invalid aliases fail analysis even when unused; an unused valid alias creates
no runtime global, function or initialization code. As with direct type spellings,
128-bit integer types can resolve but executable C emission rejects reachable
128-bit values.

Only plain immutable module declarations `let Name = typeExpression` define
aliases. They share the existing module namespace: duplicate module declarations
are rejected, but inner value bindings may hide aliases. An identifier RHS names a type only when its target is a
type (or a type position demands resolution and reports a type error); aliases
of runtime values do not become types. Value globals infer independently;
immutable data dependencies can initialize other globals, but mutable-global reads cannot. Unknown identifier RHSs without type context are diagnosed as
unknown names, not assumed to be function types. Identifier-only cycles with no
type context remain value-dependency errors; a type annotation or `@as` demand
classifies the same candidates as attempted aliases and reports type-alias cycles.

Aliases work in annotations and `@as`, and print contexts render their canonical
type names as static strings (`@println(Count)` or `"{Count}"`). They are not
general runtime values; `Count(1)` remains an error. An alias of a nominal struct
supports that struct's explicit `Alias.[ field = value ]` constructor and static methods;
this does not add numeric alias constructors, mutable/local aliases, general runtime
type values or comptime functions. Bounded `@TypeOf` queries and generic container
arguments are supported as described below. `@as` remains exact expected-type ascription, not a checked
numeric cast. See [tests/type-aliases.nov](tests/type-aliases.nov).

## Type Queries

`@TypeOf(expression)` returns an expression's canonical type at compile time,
without evaluating it. It takes exactly one operand and supports existing value
expressions: bindings, literals, arithmetic, calls (including inferred generic
calls), fields, indexing, array/string slices, constructors, arrays, blocks, conditions,
matches, loops and inferable closures. Ordinary scope and imported visibility
rules apply. Literals follow normal inference and defaults: `@TypeOf(1)` is `int`,
while `@TypeOf(@as(u8, 1))` is `u8`.

The operand is typechecked, not executed. Calls do not run, assignment does not
mutate storage, indexing does not perform runtime bounds checks, and arithmetic
does not perform runtime overflow/division checks. Thus `@TypeOf(f())` reports
the call result without calling `f`, `@TypeOf(values[999])` can report the element
type without indexing, and `@TypeOf(1 / 0)` is `int`. Invalid names, operators,
arguments, literals, match patterns, declarations and reference uses still diagnose.
Array slices validate exact native `int` bounds without evaluating the base or
bounds or checking their values for out-of-bounds failures. Unsupported language
features do not become available inside a query.

Queries do not emit runtime instructions, create loans, capture values, box mutable
bindings or demand callee bodies/converters. They inspect lexical type metadata,
so a query may mention an exclusively borrowed owner or a reference from an outer
closure scope without reading or capturing it. Query-local checks do not change
the surrounding mutation, control-flow or borrow state. Unspecialized generic
templates, namespaces and types/type aliases are not value operands; querying a
generic call with enough constraints is supported. No implicit polymorphism or
type equality operator is introduced.

For a reference `p`, `@TypeOf(p)` is its descriptor (`&T` or `&mut T`), while
`@TypeOf(p.*)` is the pointee type. `@TypeOf(&local)` can inspect an inferred
reference type without borrowing the local. Existing restrictions on actual
reference copying, rebinding, storage and escape remain unchanged.

The result is a compile-time type, not a first-class runtime value. Use it in
annotations (including `[]@TypeOf(x)`), exact ascription
(`@as(@TypeOf(x), value)`), generic type arguments (`Box(@TypeOf(x))`), or an
immutable module-level type alias (`let Count = @TypeOf(global)`). Local type
aliases remain unsupported: `let T = @TypeOf(x)` inside a function is an error.
Direct print/interpolation contexts are special: `@println(@TypeOf(x))` and
`"{@TypeOf(x)}"` emit the canonical type name as a static string, without printing
the value or invoking its `@[stringify]` converter.

```nov
let global = 42
let Count = @TypeOf(global)
let Box: (T: type) -> type = struct { value: T }
let identity: (x: `T) -> @TypeOf(x) = x
let same: (x: u8, y: @TypeOf(x)) -> @TypeOf(y) = y

let main: () = {
    let x: u8 = 7
    let values: []@TypeOf(x) = [x]
    let boxed: Box(@TypeOf(x)) = Box(@TypeOf(x)).[value = x]
    let count: Count = 1
    let copy = @as(@TypeOf(x), 8)
    @println(@TypeOf(x), "{@TypeOf(values)}", identity(count), same(x, copy), boxed)
}
```

Later function parameters and the return type may query earlier named parameters,
including in function types. In inferred generic signatures such as
``(x: `T) -> @TypeOf(x)``, the query shares the parameter's inferred type
constraints; contextual types still take precedence over integer fallback.
Expressions such as ``(x: `T) -> @TypeOf(x + 1)`` share the generic parameter's
constraints rather than defaulting it prematurely. Broader reflection (`@typeInfo`
and member enumeration) remains a proposal. See
[tests/type-of.nov](tests/type-of.nov) and
[tests/type-of-expressions.nov](tests/type-of-expressions.nov).

## Default values

`@default(T)` constructs a value of exactly the canonical type `T`, using type
syntax like `@as` (including aliases and concrete generic container types).
It takes exactly one type argument; it is not a cast or general zero-initializer.

- `bool` defaults to `false`; integers and floats to zero; `rune` to NUL
  (`'\0'`); `str` to `""`.
- Arrays default to an empty array of their exact type. The element type need
  not have a default: `@default([]() -> int)` is valid.
- Bounded integer ranges default to the empty exclusive range `0..0`.
- Structs without an explicit factory use their existing declared field defaults,
  with fresh array defaults per constructor. Every field must have a declared
  default, even if its type itself supports `@default`; missing fields are not
  recursively defaulted or zeroed. This does not broaden field-default syntax.
- Nominal structs, enums and unions may select an explicit `@[default]` factory.
  It overrides a struct's declared defaults and is required for enum/union
  defaults; no variant is selected implicitly.
- `void`, function types, references and metatypes have no default.
  `std.Result` has no automatic default. `std.Option(T)` explicitly supplies a
  factory returning `none`, without requiring a default for `T`.

```nov
let Config = struct {
    count: uint = 3,
    names: []str = ["Ada"],
}
let Theme = enum {
    light,
    dark,

    @[public]
    @[default]
    let preferred: () -> Theme = .dark
}
let main: () = {
    let config = @default(Config)
    @println(config.count, @default(Theme), @default([]int))
}
```

`@[default]` is argument-free and marks one ordinary immutable, non-generic
method with a body on a nominal struct, enum or union. Its name is arbitrary;
its signature must be exactly `() -> Owner`, with no receiver or other arguments
and the exact owning nominal return type. Generic containers are supported: a
method may return `@This()` or an alias to its concrete owner, but the method
itself must not be generic. Duplicate factories/annotations, invalid placements,
arguments and invalid concrete signatures reject even when unused. Combining
`@[default]` with `@[test]`, `@[noreturn]`, `@[extern]`, `@[export]`,
`@[stringify]` or `@[operator(...)]` rejects; `@[public]` is allowed.

Factories obey ordinary visibility: cross-module calls require `@[public]`.
An inaccessible selected factory diagnoses instead of falling back to declared
struct defaults. A factory is an ordinary call and may allocate, mutate or panic;
`@default` does not imply purity or compile-time execution. Explicit construction
such as `Config.[]` still uses declared field defaults, not the factory.

Readonly `@TypeOf(@default(T))` validates default availability, signature and
visibility without executing or demanding the factory body, producing effects,
or publishing specializations. Global initializers may use builtin data defaults
and existing declared struct defaults only where they produce compile-time-known
data. Any custom factory call reached during initializer evaluation rejects,
including `std.Option`'s factory; perform such initialization in `main` or a
function called from it. Unevaluated queries do not call factories.

`std.mem.take(&value)` returns the old value and replaces it with
`@default` of its inferred type. It is an ordinary library wrapper around
``replace(dst, @default(`T))``: the destination evaluates once, then the default
source evaluates before `replace` reads the old value or stores the replacement.
Factory effects therefore occur before replacement; a factory that panics never
reaches the replacement store. This is not a move: ordinary shallow value-transfer
semantics share array handles, copy records inline and retain shared closure cells.
The destination must be mutable and its type defaultable.

See [tests/defaults.nov](tests/defaults.nov) for seven tests covering builtin
and declared defaults, aliases/generic containers, explicit factories, Option,
managed-value sharing, runtime effects, readonly queries and reference places.

## Primitive Types
TODO
- bool
- string
- rune (distinct Unicode scalar type; see [Runes](#runes))

See also:
- [Integers](#Integers)
- [Floats](#Floats)
- [Arrays](#Arrays)

## Runes

`rune` is a distinct Unicode scalar type: `0..=0x10FFFF`, excluding surrogate
values `0xD800..=0xDFFF`. It is neither an integer nor a grapheme (visible character).
Single quotes contain exactly one scalar or escape: `'a'`, `'é'`, `'😀'`, `'\n'`,
`'\0'`, `'\''`, `'\\'`, `'\xE9'` and `'\u{1F600}'`. Rune `\xNN` denotes
that scalar value (`'\xE9' == 'é'`), not a standalone UTF-8 byte. Empty/multiple-scalar
literals, malformed UTF-8, invalid escapes and surrogate/out-of-range scalars reject.

Runes support inference, exact `@as(rune, value)` ascription, aliases, literal
globals, parameters/returns, `==`/`!=`, arrays, fields, union payloads, literal
matches (with a catchall) and scoped whole-value/array-element borrows.
`@print`/`@println` and interpolation encode runes as UTF-8, including NUL:

```nov
let main: () = {
    let accent = 'é'
    let emoji = '\u{1F600}'
    let letters: []rune = [accent, emoji]
    @println(letters[0], "Runes: {accent}{emoji}")
}
```

Rune literals can also appear directly in placeholders, for example `"{'é'}"`.
Their escapes use ordinary rune literal syntax without an extra escaping layer.
No numeric conversions, arithmetic, ordering, rune ranges or foreign ABI support
are provided. See
[`tests/runes.nov`](tests/runes.nov).

## Integers

The C backend supports signed and unsigned 8/16/32/64-bit integers. Addition,
subtraction, multiplication and signed negation wrap in two's complement, equally
in debug and release. Division truncates toward zero; remainder has the dividend's
sign. `MIN / -1` wraps to `MIN`, and `MIN % -1` is zero. Division or remainder by
zero flushes stdout, writes `panic: division by zero` or `panic: remainder by zero`
(with a newline) to stderr, and exits with status 1.

Integer bitwise `&`, `|`, `^` and unary `~` are executable for signed/unsigned
8/16/32/64-bit integers and native `int`/`uint`. Binary operands must have exactly
the same integer type; the result keeps that type and width, using two's-complement
bit patterns without overflow panics. A known operand or expected result type can
constrain literals, including through block, match and loop results. Literal bounds
are checked; unconstrained integer operands fall back to `int` only after context
and sibling inference. There is no widening or implicit signedness conversion.
Booleans are not integers: use `and`/`or` for boolean operations. Binary operands
execute once, left to right; terminal paths skip remaining operands. Match-pattern
`0 | 1` remains a literal alternative, not a computed bitwise pattern. Computed
patterns, shifts and bitwise compound assignments (`&=`, `|=`, `^=`) remain
unsupported. Precedence is unchanged: `~` binds tighter than the shared,
left-associative `& ^ |` level, which binds tighter than comparisons.

C arithmetic and binary bitwise operations use `uint32_t`/`uint64_t` working values to avoid signed overflow
and narrow integer promotions. Conversion back to signed integers relies on the
modular unsigned-to-signed conversion provided by GCC, Clang and MSVC. Shifts,
128-bit and odd-width backend integers remain unsupported. `int` and `uint` are
signed and unsigned aliases of the native target's pointer-sized fixed-width
integers: `i64`/`u64` on 64-bit targets and `i32`/`u32` on 32-bit targets. They have
identical type identity, literal bounds, wrapping arithmetic and printing behavior
to those fixed-width types, including in nested function signatures. They are not
C `int`/`unsigned int`.

If no type is inferred for an integer literal, it defaults to `int` only after
annotations, call signatures, typed sibling operands/array elements/control
branches, and generic expected-result/body/argument constraints have been tried.
This covers bare locals/globals, negation, arithmetic, arrays, printing and
interpolation: `let n = 1`, `let a = [1, 2]` and `@println(1, "{2}")` work.
Empty arrays still need an element type. There is no implicit numeric widening,
signedness conversion or size-based fallback: a literal above native `int`'s
maximum fails out of range unless given a fitting explicit type such as `u64` or
`i128` (128-bit types remain semantic-only for the C backend). The dedicated direct
range-literal rule is described in [Range](#range). Integer literals may instead
be checked directly in a float context; typed integer values are never implicitly
converted to floats. Float literals use their own late `float` fallback below.

C-specific integer aliases remain deferred.

## Floats

`f32` (IEEE binary32) and `f64` (IEEE binary64) are executable types. `float`
is a canonical alias of `f32` on 32-bit targets and `f64` on 64-bit targets, not
C `float` on every target. These are accepted, implemented rules, not a proposal.

Float literals default to native `float` only after annotations, signatures,
typed siblings/array elements/control branches and generic constraints have been
tried. Integer literals are also allowed directly in float contexts. Already typed
integer, `f32` and `f64` values require exact type matches: no implicit conversions,
widening or narrowing. `@as(f32, 1)` supplies literal context;
`@as(f32, typed_f64)` is not a conversion. No numeric cast feature exists yet.

Decimal and hexadecimal float literals (for example `1.5`, `1e-3`, `0x1.8p1`)
round directly to the selected target width. Finite literal overflow diagnoses;
subnormals and underflow, including signed zero, are supported. Arrays, struct
fields, union payloads, function parameters/results, closures, generic
specializations and bounded `@TypeOf` queries all support `f32`/`f64`. Type queries
report canonical fixed-width names, including for the native alias.

`+ - * /`, unary negation, `+= -= *= /=`, `== !=` and ordering use IEEE semantics.
Compounds work on mutable locals, supported fields and array elements. Division
by zero produces infinity or NaN rather than an integer-style panic. NaN compares
unequal to every value, including itself, and all ordered comparisons with NaN are
false. Positive and negative zero compare equal. Array membership uses the same
equality, so NaN is never found and either zero matches the other. `%`/`%=`, bitwise
operations, ranges and indices remain integer-only; float match subjects are deferred.

Printing, interpolation and nested default formatting use round-trip-safe `%.9g`
for `f32` and `%.17g` for `f64`, with normalized `nan`, `inf`, `-inf` and `-0`.
This is **not shortest-decimal formatting**. Existing `@[stringify]` hooks and
shallow value-transfer rules are unchanged; float leaves add no GC roots.

The C backend maps `f32` to C `float` and `f64` to C `double`. Generated C guards
IEEE widths, binary radix, subnormal support and `FLT_EVAL_METHOD == 0`, rejects
fast-math, and disables FP contraction. Embedding code must preserve the C numeric
locale and normal round-to-nearest rounding environment. The scalar `@[extern]` /
`@[export]` ABI includes both widths. See `tests/floats.nov`.

`f16`, `f80`, `f128` and `c_longdouble` remain deferred.

## Function Pipes

`value |> function` is exactly unary application `function(value)`, including
**callee-first** evaluation: evaluate the RHS callee before the LHS argument,
not a new left-to-right pipeline effect order. Chaining is left-associative.
Named functions and function values require exactly one parameter; its exact type
constrains literals (`10 |> fibo`). `value |> @print` and `value |> @println`
accept printable values (including floats and aggregates) and return void,
including unconstrained numeric expressions via the normal `int`/`float` fallbacks. No partial application or implicit conversions occur.

The unchanged [`tests/fibo.nov`](tests/fibo.nov) now runs:

```sh
nov run tests/fibo.nov          # 55
nov run tests/fibo.nov --debug  # 55
nov run tests/fibo.nov --release # 55
```

## Operators
<!-- Yes this is not really lisible as raw text -->
| Name                  | Syntax             | Types                                        | Remarks                                                             |
|-----------------------|--------------------|----------------------------------------------|---------------------------------------------------------------------|
| Assignment            | a = b              | All types                                    | `a` is an identifier and `b` is an expression.                      |
| Addition              | a + b <br> a += b  | [Integers](#Integers) <br> [Floats](#Floats) | TODO                                                                |
| Concatenation         | a + b <br> a += b  | `str` <br> [Arrays](#Arrays)                | Strings and arrays: `+`/`+=`                          |
| Substraction          | a - b <br> a -= b  | [Integers](#Integers) <br> [Floats](#Floats) | TODO                                                                |
| Negation              | -a                 | [Integers](#Integers) <br> [Floats](#Floats) | TODO                                                                |
| Multiplication        | a * b <br> a \*= b | [Integers](#Integers) <br> [Floats](#Floats) | TODO                                                                |
| Division              | a / b <br> a /= b  | [Integers](#Integers) <br> [Floats](#Floats) | TODO                                                                |
| Remainder Division    | a % b <br> a %= b  | [Integers](#Integers)                        | TODO                                                                |
| Bit Shift Left        | a << b             | [Integers](#Integers)                        | TODO                                                                |
| Bit Shift Right       | a >> b             | [Integers](#Integers)                        | TODO                                                                |
| Bitwise And           | a & b              | [Integers](#Integers)                        | Executable; exact matching integer types                                                                |
| Bitwise Or            | a \| b             | [Integers](#Integers)                        | Executable; exact matching integer types                                                                |
| Bitwise Xor           | a ^ b              | [Integers](#Integers)                        | Executable; exact matching integer types                                                                |
| Bitwise Not           | ~a                 | [Integers](#Integers)                        | Executable; same-width integer complement                                                                |
| Logical And           | a **and** b        | bool                                         | TODO                                                                |
| Logical Or            | a **or** b         | bool                                         | TODO                                                                |
| Boolean Not           | !a                 | bool                                         | TODO                                                                |
| Equality              | a == b             | [Comparable values](#value-equality)          | Exact-type structural equality or nominal hook                       |
| Inequality            | a != b             | [Comparable values](#value-equality)          | Negation of equality                                                 |
| Greater Than          | a > b              | [Integers](#Integers) <br> [Floats](#Floats) | TODO                                                                |
| Greater or Equal      | a >= b             | [Integers](#Integers) <br> [Floats](#Floats) | TODO                                                                |
| Less Than             | a < b              | [Integers](#Integers) <br> [Floats](#Floats) | TODO                                                                |
| Less or Equal         | a <= b             | [Integers](#Integers) <br> [Floats](#Floats) | TODO                                                                |
| Bind                  | a >>= \|b\| ...    | Monads                                       | TODO                                                                |
| Function Pipe         | a \|> f            | [Functions](#Functions)                      | TODO                                                                |
| Member Search         | a **in** b         | [Arrays](#Arrays)                            | TODO                                                                |
| Access                | a\[b]              | [Arrays](#Arrays)                            | Array elements and immutable string scalars supported          |
| Field / Method Access | a.b                | All types                                    | TODO                                                                |
| Reference Type        | &T <br> &mut T     | Supported non-void runtime types              | Local readonly / mutable-pointee descriptor; independent of binding `mut` |
| Reference Of          | &a                 | Local owner or supported local-array element  | Whole-local mutability follows the binding; element mutability follows array capability |
| Dereference           | p.*                | Local reference                              | Required for every pointee read/write, including `p.*.field`, `p.*[i]`, `p.*()`; never automatic |
| Unwrap or Rethrow     | a.!                | Result <br> Option                           | Unwrap a value or return if it's wrong (`.err`, `.none`).           |

## Precedence
```
x() x[] x.y x.! x.*
!x -x ~x &x
* / %
+ -
<< >>
& ^ | in
== != < > <= >=
and
or
|> >>=
= *= /= %= += -=
```

## Value equality

Default `==` and `!=` require exactly matching operand types. Direct comparisons
may also use an exact mixed-type `equal` hook declared on either nominal operand
owner; there are no implicit conversions. Contextual literals may obtain their
type from the other operand or a unique matching hook parameter where possible.
Default equality supports:

- `bool`, integers and runes by value; `str` by exact UTF-8 bytes and length,
  including embedded NUL, not backing-storage identity.
- `f32`/`f64` using IEEE equality: NaN is unequal to every value, including itself;
  positive and negative zero compare equal. These rules also apply inside aggregates.
- Arrays by length first, then corresponding elements recursively in index order.
- Records by corresponding fields recursively in declaration order. Named structs
  require the exact nominal type (including generic type arguments), not merely
  matching layouts; anonymous records require the same exact structural type.
- Tagged unions by exact nominal type, then active tag and active payload
  recursively; payloadless alternatives need no payload comparison.
- Enums by exact nominal type and tag identity.

Structural traversal short-circuits at the first difference. Functions/closures,
references and ranges have no default equality. An aggregate containing a
noncomparable field or payload is not structurally comparable unless an enclosing
valid nominal hook replaces that traversal. Storage support alone does not imply
equality support. Equality hooks apply recursively to array elements, record
fields and active union payloads, and to comparisons performed by `value in array`.
Same-type structural equality remains available unless an exact `(Self, Self)`
`equal` hook replaces it; an unrelated mixed-type equality hook does not block
that fallback. Membership still requires the needle's exact array element type;
mixed-type direct `==` / `!=` hooks do not broaden membership.
Operands evaluate once, left to right, preserving the left value across RHS
effects. Hooks may allocate, panic or have side effects; structural traversal
itself does not allocate. Ordinary snapshots and hook arguments share array
handles. Static traversal protection rejects true source writes from equality
hooks, allows cloned/unrelated writers, and remains conservative for nested unknown hooks. `!=` is the negation of the same equality operation, not a separate hook.

Enum `match` patterns always compare raw tag identity, bypassing equality hooks.
A hook cannot change which enum pattern matches, even when the match is inside
that hook's own body.

## Operator Overloading

Operator overloading supports mixed operand and result types in this subset:

| Tags | Signature | Operators |
| --- | --- | --- |
| `equal`, `less_than` | `(A, B) -> bool` | `==`, `<` |
| `add`, `sub`, `mul`, `div`, `rem` | `(A, B) -> R` | `+`, `-`, `*`, `/`, `%` |
| `bit_and`, `bit_or`, `bit_xor` | `(A, B) -> R` | `&`, `\|`, `^` |
| `neg` | `(Self) -> R` | unary `-` |

Attach `@[operator(.tag)]` to an ordinary immutable, non-generic method with a
body on a nominal struct, union or enum. At least one parameter must be the exact
owner type or a readonly reference to it, including concrete generic arguments;
the other binary parameter may have a different type. Each parameter can be a
value `T` or exact readonly `&T`, independently. Generic containers may use
`@This()` for their concrete hooks. Mutable-reference parameters and reference
returns remain unsupported. `R` may be any ordinary non-reference return type,
including `void`; `equal` and `less_than` must return `bool`.
Invalid concrete hook signatures reject even when unused.

Within an owner, there is at most one hook per operator and ordered parameter
signature after removing one top-level readonly `&` from parameters. For example,
`(Entry, Entry)` and `(&Entry, &Entry)` conflict rather than forming separate
overloads; return types cannot distinguish duplicates either. Method names are arbitrary
but must be distinct: ordinary function names are not overloaded. The attribute
takes exactly one literal tag, cannot be repeated, and cannot be combined with
`test`, `noreturn`, `extern` or `export`.

Binary lookup searches both nominal operand owners for the operator and exact
ordered underlying value types, ignoring the readonly-reference parameter spelling.
A unique matching hook is selected; multiple matches
are an ambiguity error, with no preference for either owner. No implicit
conversions are used. Untyped literals receive a unique hook parameter's context
where possible. An expected result type never participates in dispatch.

```nov
let std = @import("std")
let Key = struct {
    value: int,
    ignored: str,

    @[public]
    @[operator(std.builtin.Operator.equal)]
    let same: (a: &Key, b: &Key) -> bool = a.value == b.value
}
let main: () = {
    let a = Key.[value = 1, ignored = "first"]
    let b = Key.[value = 1, ignored = "second"]
    @println(a == b) ; true
    @println(a != b) ; false: derived from the same hook
    @println(a in [b]) ; true: membership uses the same hook
}
```

The contextual `.equal` form and qualified `std.builtin.Operator.equal` form
select the same operator. Qualified arguments must resolve to the canonical
`Operator` enum exposed by `std.builtin`; an unrelated enum with an `equal` tag
is rejected. This is literal tag syntax, not an arbitrary computed expression.
Private visibility is honored: a matching imported hook requires `@[public]`;
a matching private hook diagnoses rather than being silently ignored. Invalid
concrete signatures and inaccessible matching nested hooks also diagnose rather
than enabling structural fallback. An exact `(Self, Self)` equality hook replaces
comparison for the whole nominal value; unrelated mixed signatures leave
same-type structural equality intact. Hooks remain callable as ordinary methods.
Unmarked `eql` or `equal` methods have no automatic effect, and there is no global
overload lookup.

Prefer readonly-reference parameters for large structs/unions. Operator syntax
still takes values: operands evaluate once in source order before any temporary
borrow is created. Hooks borrow those evaluated snapshots only for the call,
including rvalue operands. References cannot escape, and GC retains managed
owners throughout. Shared array fields remain shared; this is not a deep copy.
Nested structural equality, membership and extrema also support readonly/mixed
comparators while retaining existing traversal and alias checks. A source
reference is not implicitly dereferenced: use `p.* + value`, not `p + value`.
Direct method/function calls still require arguments matching the declared
reference types; this does not add general implicit argument borrowing.

Only `less_than` is required for ordering: `a > b` calls `less_than(b, a)`,
`a <= b` is `!less_than(b, a)`, and `a >= b` is `!less_than(a, b)`. There are no
independent tags for these derived comparisons. For mixed types, `>` and `<=`
therefore look up the reversed `(B, A)` signature, while `>=` uses `(A, B)`.
Operands still evaluate and are snapshotted once in source order, left to right,
before any argument reversal. This boolean-negation derivation
is not floating-point partial-order semantics: hook authors are responsible for
the order they define. There is no default structural ordering.

`+=`, `-=`, `*=`, `/=` and `%=` derive from their respective binary hooks, whose
result must exactly match the LHS type. For example, `Vector *= float` may use
`mul(Vector, float) -> Vector`, but `mul(Vec, Vec) -> float` cannot implement
`Vec *= Vec`. Operands evaluate once, left to right. Compound assignment preserves
the pre-RHS LHS value and target snapshots, with the same semantics as builtins; the final
store may overwrite an RHS reassignment. Hooks are ordinary calls and may
allocate, mutate or panic. Readonly `@TypeOf` validates hooks without running them
or publishing specializations. Direct mixed equality, derived `!=` and exact-type
membership follow the rules above.

`std.builtin.Operator` declares exactly these tags: `equal`, `less_than`, `add`,
`sub`, `mul`, `div`, `rem`, `try`, `deref`, `deref_mut`, `index`, `index_mut`, `neg`,
`bit_and`, `bit_or`, `bit_xor`, `shl`, `shr`. `shl`, `shr`, `try`, `deref`,
`deref_mut`, `index` and `index_mut` remain reserved and unsupported as overloads;
no shifts are implemented. Printing customization remains separate via `@[stringify]`.

See [`tests/operators.nov`](tests/operators.nov) for seven tests covering a
scalar `Number`, generic containers, compound targets, evaluation/snapshot
behavior, and enum/union hooks. See
[`tests/mixed-operators.nov`](tests/mixed-operators.nov) for mixed operators.

## Strings

The type is spelled `str`, replacing the former `string` primitive without a
compatibility alias. Migrate annotations, type arguments and `@[stringify]`
results to `str`; printed types and `@TypeOf` use `str` too. The `std.string`
namespace, string literals and runtime behavior are unchanged.

`str` is immutable, valid UTF-8 on every platform, including Windows. Assignment,
initialization, parameters and returns share immutable storage; `let mut` allows
replacing the binding, never changing bytes. `+` concatenates strings, evaluating
operands once, left to right. For a mutable local, `s += rhs` captures the old string
before evaluating `rhs`, concatenates, then replaces `s`. RHS effects may replace
`s`; a return, break or continue skips the final concatenation and store without
undoing those effects. Shared originals remain unchanged, including for `s += s`.
Concatenation checks length overflow and allocates GC-managed backing; allocation
failure panics.

`==` and `!=` compare exact UTF-8 bytes and byte length, including embedded NUL,
not storage addresses. Both operands must be strings; the result is `bool`.
Operands evaluate once, left to right, retaining the left value even if the RHS
replaces its binding or allocates. Comparison itself does not allocate. Equality
is case-sensitive and performs no Unicode normalization: `"é" == "e\u{301}"`
is false, while `"é" == "\u{e9}"` is true. A return, break or continue in an
operand skips the remaining comparison without undoing earlier effects.

Ordering (`<`, `<=`, `>`, `>=`), other operators (including `-=`, `*=`, `/=` and
`%=`) and grapheme operations remain deferred. Scalar string iteration is
supported (see [Loop](#loop)).
`[]str` and supported record arrays share their array object at value boundaries, with
shared immutable string descriptors; nested arrays share their object handles.

`text[index]` decodes one Unicode scalar as **exactly `rune`**, using a native signed
`int` index. Indices count scalars, not bytes or graphemes; `-1` is the last scalar. Out-of-bounds access,
including indexing an empty string, panics with `string index out of bounds` in
all build modes. No implicit integer widening or index signedness conversion occurs.
The string and index evaluate once, left to right; the string value is captured
before index effects can replace its binding or trigger GC. Indexing scans UTF-8
in O(n) time and allocates nothing; internal storage remains UTF-8 bytes.

```nov
let main: () = {
    let text = "é😀\0"
    let first: rune = text[0] ; 'é'
    let last: rune = text[-1] ; '\0'
    @assert(text[1] == '😀')
    @assert(@len(text) == 3)
    @println("First: {first}", last)
}
```

Embedded NUL is an ordinary scalar; continuation bytes are not exposed by indexing.
Indexed assignment, compound assignment and string-element
borrows are unsupported, even for `let mut` bindings. Whole-string aliases retain
the existing borrowing rules. Chained reads such as `strings[0][1]` work for arrays
of strings; nested arrays separately support chained value reads, not direct
chained indexed writes. See
[`tests/string-bytes.nov`](tests/string-bytes.nov), which keeps its historical
filename but now demonstrates Unicode scalar indexing and length.

String slicing supports `text[start..end]`, `text[..end]`, `text[start..]` and
`text[..]`, using either half-open `..` or inclusive `..=`. Bounds are native `int`
Unicode scalar offsets; negatives count from the scalar end. An explicit inclusive
end must name an existing scalar, and is converted to an exclusive boundary by
adding one **after** normalization. For example, `"é😀x"[0..=1] == "é😀"` and
`text[..=-1]` includes the last scalar. An explicit inclusive end equal to `@len(text)`
is out of bounds, even for an empty slice.

Omitted bounds default to 0 and the scalar length for either operator:
`text[1..=] == text[1..]`, `text[..=] == text[..]`. After conversion,
`0 <= start <= exclusive_end <= len` must hold; invalid bounds panic in every build
mode without clamping. Adjacent reversed inclusive bounds can describe an empty
slice: `"abc"[2..=1] == ""`; further-reversed bounds panic. `""[..=]` is valid,
but `""[..=0]` panics because no scalar exists at index 0.
The base, start and end evaluate once, left to right. Slicing returns an immutable,
allocation-free UTF-8 view sharing the original GC owner, without copying bytes;
even a small view retains the full allocation. `@len(text)` still counts Unicode scalars.
For example, `"é😀x"[1..-1] == "😀"`. Unlike these string views,
[array slices](#slice) borrow readonly array views, initially without escape support. See
[`tests/string-slices.nov`](tests/string-slices.nov).

For editing, keep the distinction between a mutable binding and mutable storage:
`s += "more"` produces a new immutable string and rebinds `s`, preserving older
copies. `std.string.toBytes` makes an independent `[]u8` copy, and
`std.string.fromBytes` validates bytes and returns a recoverable UTF-8 error or an
independent immutable string (see [conversions](#standard-library-string-conversions)).
A separate stdlib builder for UTF-8 editing and independent immutable snapshots
remains **unimplemented**; there is no second built-in mutable-string type.
Rune decoding through indexing is implemented;
forward scalar iteration is also implemented (see [Loop](#loop)); grapheme
operations remain deferred.

For a `str`, `@len(text)` is the Unicode scalar count as native `uint`, **not byte length or a grapheme
count**. It scans UTF-8 in O(n) time without allocations. `@len("é")` and `@len("😀")`
are both 1; `@len("e\u{301}")` is 2 and `@len("")` is 0. Literals use the existing escapes (`\n`, `\r`,
`\t`, `\\`, `\"`, `\'`, `\0`, `\xNN`, `\u{...}`, `\{`, `\}`). Decoded bytes
must be valid UTF-8; NUL is valid, including through `\x00` or `\u{0}`. Invalid
escapes/UTF-8 report source locations. Unescaped `{expression}` interpolates a
scalar value, including function calls; use `\{` and `\}` for literal braces.

`@print`/`@println` write exact UTF-8 bytes with explicit lengths, including embedded
NUL, with the same spaces, buffering, checked writes/final flush and panic behavior
as scalars. Windows stdout is switched to binary mode on the first print to avoid
newline translation; this is UTF-8 byte output, not UTF-16 console conversion.
Immutable and mutable string globals support explicit `str` annotations or
inference from plain literals, under the same compile-time-known data rules as
other globals. Initializers cannot call runtime functions or read mutable globals.
Global interpolation remains rejected; move it into a function.

```nov
let prefix: str = "Hello"
let identity: (text: str) -> str = text
let main: () -> void = {
    let mut text = prefix + ", 世界!"
    let shared = identity(text)
    text += " Again!"
    @println(shared, @len(shared), text)
}
```

See [`tests/strings.nov`](tests/strings.nov), which also demonstrates escaped
braces, embedded-NUL output and byte-exact equality across independent allocations.
String formatting preserves literal tokens and escapes.
Literals use static read-only bytes with a null GC owner; concatenation results
have an exact scalar GC backing descriptor. Only managed owner fields are traced,
never static byte pointers. Temporaries use the same precise root frames as arrays.

### Standard-library string conversions

- `std.string.toBytes(text: str) -> []u8`
- `std.string.fromBytes(bytes: []u8) -> std.Result(str, std.string.Utf8Error)`
- `std.string.Utf8Error = enum { invalidUtf8, }`

```nov
let std = @import("std")
let bytes = std.string.toBytes("é😀\0")
@assert(@len(bytes) == 7) ; byte count, unlike string scalar @len(text)
let result = std.string.fromBytes(bytes)
@assert(result.unwrapOr("") == "é😀\0")
@assert(std.string.fromBytes([0xFF]).isErr())
```

Both directions copy: changing the returned array cannot alter the source string,
and changing the source array cannot alter a decoded string. Strings have immutable
UTF-8 ownership; results survive source rebinding, scope exit and GC churn. Exact
bytes, including NUL, are preserved without normalization. `fromBytes` fully
validates UTF-8 in ordinary Nov before calling the low-level primitive; malformed,
overlong, surrogate, out-of-range and truncated sequences return
`.err[.invalidUtf8]`, never an invalid-UTF-8 primitive panic. Valid input returns
`.ok[text]`; allocation failure still panics normally. Use `.!` in a compatible
Result-returning function or match the result and `Utf8Error`. These ordinary
wrappers are first-class functions and support `@TypeOf` queries.

The low-level `@stringToBytes(text: str) -> []u8` and
`@stringFromBytes(bytes: []u8) -> str` intrinsics also copy; the latter **panics
on invalid UTF-8 in every build mode** rather than returning a Result. Prefer the
validated public wrapper for arbitrary bytes. These are narrow runtime conversions,
not general casts or approval of arbitrary compile-time execution; `@as` remains
expected-type ascription. No builder, normalization or optimization is added.
See [tests/string-conversions.nov](tests/string-conversions.nov) for exact
stdout and nine tests, and [lib/README.md](lib/README.md#string-conversions).

### Standard-library integer parsing

`std.string.parseInt(text: str) -> std.Result(int, std.string.ParseIntError)`
and `parseUint(text: str) -> std.Result(uint, std.string.ParseIntError)` parse
strict decimal ASCII digits into pointer-sized integers. Signed parsing accepts
an optional `+` or `-`; unsigned parsing accepts `+` but rejects `-`, including
`-0`. Leading zeros are allowed. Empty/sign-only input, whitespace, underscores,
base prefixes, non-ASCII digits and trailing characters are invalid. Use `trim`
explicitly when desired.

Errors are `.invalidInput` and `.overflow`; successful values never silently wrap.
The full native range is supported, including minimum signed `int`. Parsing is
ordinary Nov code, scans once without allocation, and does not modify the input.
Arbitrary destination widths, radices and float parsing are not implemented.

```nov
let std = @import("std")
let value = std.string.parseInt("-42").unwrapOr(0)
let count = std.string.parseUint("+123")
```

See [`tests/integer-parsing.nov`](tests/integer-parsing.nov) for error
matching, `.!` propagation, callbacks and native-boundary tests.

### Standard-library string search

Import `std` and use its `string` namespace:

```nov
let std = @import("std")
let found = std.string.find("é😀z", "z") ; Option(uint).some[2]
let starts = std.string.startsWith("é😀z", "é")
let ends = std.string.endsWith("é😀z", "😀z")
let contains = std.string.contains("a\0b", "\0")
```

`find` returns the first match's zero-based Unicode scalar index as `Option(uint)`;
no match yields none. Matching is exact and case-sensitive, including embedded
NUL, without normalization or grapheme processing. An empty pattern matches at
zero, even in an empty string; empty prefixes and suffixes always match.
These ordinary library functions work with immutable views and use normal eager
argument evaluation. Their initial scalar-indexing/slicing implementations may
rescan UTF-8; optimization remains deferred. See
[`tests/string-search.nov`](tests/string-search.nov) and
[`lib/README.md`](lib/README.md#string-search).

### Standard-library string splitting

`std.string.split(text, separator)` returns `[]str`, preserving empty fields:

```nov
let parts = std.string.split("one::three", ":")
@assert(@len(parts) == 3)
@assert(parts[0] == "one" and parts[1] == "" and parts[2] == "three")
```

Separators match exactly and non-overlappingly from left to right, including
Unicode and embedded NUL, without normalization or case folding. Leading,
trailing and adjacent separators produce empty fields. Empty input with a
nonempty separator returns `[""]`; no match returns the whole input as one field.
An empty separator returns `[text]`, including `[""]` for empty input.

The fields are immutable shared-owner slices, not copies of the source bytes;
the split operation allocates a fresh outer array; later array transfers share it.
Returned views retain the source owner after the input binding is dropped or
replaced. Existing allocation-failure behavior applies, and performance work stays
deferred. See [tests/string-split.nov](tests/string-split.nov) and
[lib/README.md](lib/README.md#string-splitting).

### Standard-library string joining

`std.string.join(parts: []str, separator: str) -> str` inserts a separator
between consecutive parts. Empty input returns `""`, a singleton returns its
content, and an empty separator concatenates the parts. Empty parts still delimit
separators: joining `["", "a", ""]` with `"|"` yields `"|a|"`.

```nov
@assert(std.string.join(["red", "green", "blue"], ", ") == "red, green, blue")
```

The exact UTF-8 bytes, including NUL and combining scalars, are preserved without
normalization or case folding. Arguments evaluate once, left to right; inputs
remain unchanged and results survive input rebinding or scope exit. This ordinary
Nov helper uses existing string `+`, with potentially quadratic repeated copying,
not a compiler builtin or optimized builder. Allocation failure panics normally;
optimization remains paused. See [tests/string-join.nov](tests/string-join.nov)
for the runnable regression and five tests, and
[lib/README.md](lib/README.md#string-joining).

### Standard-library string transforms

- `std.string.trim(text: str) -> str` removes leading/trailing Unicode
  `White_Space`, returning an immutable shared-owner slice. The exact property is
  U+0009–000D, U+0020, U+0085, U+00A0, U+1680, U+2000–200A, U+2028,
  U+2029, U+202F, U+205F and U+3000. Interior whitespace, BOM, zero-width
  characters, NUL and combining marks are preserved.
- `std.string.replace(text: str, pattern: str, replacement: str) -> str`
  replaces exact, case-sensitive, non-overlapping matches left to right. UTF-8
  bytes and embedded NUL are preserved, without normalization. An empty replacement
  deletes matches; an empty pattern preserves the input content, including empty
  input. Arguments still evaluate eagerly.
- `std.string.repeat(text: str, count: uint) -> str` concatenates `count`
  copies. Zero count or empty text returns `""`; empty text skips the loop even
  at maximum `uint`.

```nov
@assert(std.string.trim("\u{3000} é😀\t") == "é😀")
@assert(std.string.replace("banana", "ana", "X") == "bXna")
@assert(std.string.repeat("é", 3) == "ééé")
```

These are ordinary Nov functions with eager, once-only, left-to-right argument
evaluation and no callbacks. Inputs stay unchanged; results survive source scope
exit/rebinding. `trim` uses scalar-aware native `int` slice offsets without casts;
`replace` reuses `split`/`join`, and `repeat` uses existing string `+`. Repeated
concatenation can copy quadratically; no builder or optimization is introduced.
Allocation failures panic normally. See
[tests/string-transform.nov](tests/string-transform.nov) for the runnable
example and seven tests, and [lib/README.md](lib/README.md#string-transforms).

## String Interpolation

`"{expression}"` evaluates an expression in the current lexical scope and produces
an immutable `str`. Placeholders support `bool` (`true`/`false`), signed and
unsigned fixed-width integers (`i8`/`u8` through `i64`/`u64`), native `int`/`uint`
(exact decimal, including minimum/maximum values), runes (UTF-8 encoded scalars),
and strings (unchanged bytes).
Arrays, nominal enums, structs and concrete generic or non-generic unions use the
same recursive default representations as print: `[a, b]`, `Entry[ field: value, ... ]`
(or `Empty[]`), `Message.tag[payload]` or payloadless `Message.tag`, and enum
`Color.tag`. Default record union payloads flatten to `Message.entry[ field: value, ... ]`.
Strings/runes remain raw, not quoted or escaped. Nominal values at every depth
prefer an explicit container method marked `@[stringify]` with exact signature
`(SelfType) -> str` or `(&SelfType) -> str`, invoked once in traversal order. A hook overrides the value
and stops recursion; a record
payload hook produces `Message.entry[ <custom output> ]` rather than flattened
fields. Malformed/inaccessible hooks reject even when nested, and only a missing
hook permits structural fallback. Functions/closures, ranges and void values
(other than payloadless union alternatives) have no default representation;
aggregates containing them require a valid enclosing hook that stops recursion.
Each placeholder expression evaluates once, then converts once immediately before
proceeding to the next chunk or placeholder. Aliases preserve exact hook signatures;
allocating converters and managed payloads stay rooted. No global overload lookup
is introduced. Terminal expressions skip conversion and later placeholder effects.
Ordinary integer fallback applies after contextual inference; no widening is introduced.
Compile-time types such as `{int}`
and `{MyType}` emit canonical, unqualified static name strings, not runtime type
values. Inline `[]int` is outside the existing interpolation parser grammar; use a
type alias instead.

```nov
let describe: (n: int, ready: bool) -> str = "n={n}, ready={ready}"
```

Placeholders use the normal expression parser and checker: identifiers, calls
(including nested calls), scalar operators, array access and `@len(value)` work with the
usual type contexts. For example, `"{describe(1, 5, 5)}\n{describe(5, 1, 3)}"`
uses the callee's parameter types for the numeric arguments. Existing lexical
scope, shadowing and declaration-before-use rules apply; spaces are allowed.
Bare integer placeholders use `int` fallback (`"{1}"` works); float placeholders
use late native `float` fallback and the [float formatting contract](#floats).

Placeholders can contain double-quoted string literals, single-quoted rune
literals and nested interpolated strings. Inner literals use their ordinary
syntax: do not escape their delimiting quotes for the outer string or add an
extra escaping layer for escaped quotes, backslashes or Unicode escapes.

```nov
let greet: (name: str) -> str = "Hello, {name}"
let main: () = {
    let name = "Ada"
    @println("{"a"}")                 ; a
    @println("{greet("Ada")}")        ; Hello, Ada
    @println("{'é'}")                 ; é
    @println("{"hello {name}"}")      ; hello Ada
    @println("{"\""}")                ; one double quote
    @println("{"\\"}")                ; one backslash
    @println("{"\u{e9}"}")            ; é
    @assert("{"\0\u{0}\x00"}" == "\0\0\0")
}
```

The shared scanner balances strings, placeholders, runes and quoted identifiers
with a fixed limit of **128 frames** (not 128 nested interpolations). Scanning
quoted tokens does not broaden the expression grammar or enable otherwise
unsupported quoted-name expressions. Raw newlines and raw NUL bytes in source
literals remain rejected; escapes such as `\n`, `\0`, `\x00` and `\u{0}` retain
their ordinary literal meaning. Decoded strings must still be valid UTF-8.

Each whole placeholder must remain one expression in the bounded ordinary
expression grammar. Outside literal tokens, blocks/braces, control flow,
comments and backslashes remain unsupported, as do captures and format options
such as `"{n:02}"`. Trailing tokens and malformed/unescaped braces diagnose
rather than silently printing text; punctuation inside a literal belongs to that
literal, not the surrounding placeholder grammar. Existing `\{` and `\}` escapes
are unchanged, and braces produced by `\xNN` or `\u{...}` remain literal. Doubled
braces (`{{` / `}}`) are **not** literal-brace escapes; that proposal is not
approved or implemented. Inserted strings are never reinterpreted.

Chunks and placeholders evaluate once, left to right. UTF-8 bytes and embedded NUL
are preserved, with no Unicode normalization. String placeholders share storage;
integer conversions and concatenations allocate rooted GC backing. Aggregate
conversion is one-pass rooted string accumulation, invoking nested hooks exactly
once rather than measuring and replaying traversal. It can allocate multiple
strings; outer chunk concatenations retain their existing costs. Direct default
aggregate printing streams after ordinary evaluation/shallow transfers without building a
formatting string, but nested hooks can allocate and have user-code effects.
Concatenation checks length overflow; allocation failure panics. This minimal implementation uses
successive concatenations (potentially quadratic copied bytes for many chunks),
not an optimized string builder. Interpolation works independently of printing,
including equality, `@len(value)`, branch results and returns; globals still require
literal initializers, not interpolation or eager evaluation.

The formatter preserves the single literal token, including its chunks, escapes
and placeholders. See [`tests/interpolation.nov`](tests/interpolation.nov)
for a runnable FizzBuzz match with a conditional loop, and
[`tests/fizzbuzz.nov`](tests/fizzbuzz.nov) for the bounded integer range-loop
version. General iterator syntax remains deferred.

## Concurrency
TODO

## Builtins
### Functions
- `@import(path: str)`: Import a nov file. See [Visibility](#Visibility) for which declarations gets imported.
- `@len(value) -> uint`: Array element count, string Unicode scalar count, or finite bounded integer range cardinality. Evaluates the operand once; range count overflow panics in every mode (a known global-initializer overflow is a compile error). No record-field protocol or synthetic `.len` property. See [Range](#range).
- `@clone(value)`: Recursively detach arrays, struct fields and active union payloads; strings and closure environments stay shared. See [Explicit cloning](#explicit-cloning).
- `@default(T) -> T`: Construct the exact type's builtin/declared default or call its explicit nominal `@[default]` factory. Not general zeroing; see [Default values](#default-values) for unsupported types, visibility and global-initializer restrictions.
- `@TypeOf(expression)`: Implemented unevaluated compile-time query of an expression's canonical type; see [Type Queries](#type-queries). The operand is typechecked, not executed; the result is not a runtime type value.
- `@stringToBytes(text: str) -> []u8`: Copy exact UTF-8 bytes, including NUL, into an independent mutable array. Allocation failure panics normally.
- `@stringFromBytes(bytes: []u8) -> str`: Validate and copy into independently owned immutable UTF-8. Invalid UTF-8 panics in debug and release; use `std.string.fromBytes` for recoverable validation errors. Allocation failure panics normally. Neither intrinsic normalizes text or provides general casts/comptime execution.
- `@typeInfo(...)`: Proposed type-information reflection; not implemented.
- `@This()`: Returns the type of the current container
- `@print(...)`: Output args separated with a space to stdout; returns void. Supports bool, fixed/native integer, f32/f64, raw rune/string and recursive default array/struct/union/enum formatting. Nominal values at any depth prefer an explicit `@[stringify]` method with exact signature `(SelfType) -> str` or `(&SelfType) -> str`, called once per encountered value in traversal order and stopping structural recursion. Top-level hooks run immediately after argument evaluation; nested hooks run during traversal. Malformed/inaccessible hooks reject even when nested. Compile-time types emit canonical static name strings. Interpolated strings work like other strings. See the printing contract above.
- `@println(...)`: Same as print with a newline at the end, including with no args.
- `@fprint(file: File, ...)`: Same as print but output to a specific file. Returns a Result<>.
<!-- - `@eprint(...)`: Same as print but output to stderr. -->
<!-- - `@printf(fmt: #str, args: ...)` works like std.fmt.format and print to stdout -->
- `@panic(s: str)`: A terminal, void-returning builtin following the `@[noreturn]` contract. Evaluate exactly one string argument once, attempt to flush stdout, write `panic: <message>\n` to stderr, then exit with code 1. Messages are length-based UTF-8 bytes, including embedded NUL. No backtrace is produced; debug and release behave identically.
- `@max(values: []T) -> T` / `@max(a: T, b: T, ...) -> T`: Maximum of one array or at least two same-type values; see [Minimum and maximum](#minimum-and-maximum).
- `@min(values: []T) -> T` / `@min(a: T, b: T, ...) -> T`: Minimum under the same rules.
- `@dump(expr)`: TODO: https://docs.vlang.io/builtin-functions.html#dumping-expressions-at-runtime
- `@embedFile()`: TODO, also allow for compressing the file
- `@sizeOf()`: TODO
- `@bitSizeOf()`: TODO
<!-- - `@as(T: type, arg: any)`: Cast arg to T if possible. -->
<!-- - `@bitCast()`: Same as zig -->
- `@swap(a: any, b: @Typeof(a))`
- `@unreachable()`: TODO
- atomic stuff
- `@memcpy()` or `@dupe()`? (proposed)
- math func? prob no, put them in std.math
<!-- - `@fieldParentRef()` similar to `@fieldParentPtr()` from zig, useful for C-style OOP -->
- `@call()`: TODO
- `@volatile_load()`: TODO
- `@volatile_store()`: TODO

### Explicit cloning

`@clone(value)` accepts exactly one ordinary value and evaluates it exactly once.
Arrays receive independent storage recursively, including arrays nested in
struct fields and active union payloads. Scalars, enums and ranges keep their
values; strings share immutable bytes, and functions/closures keep the same
identity and shared captured environment. A void operand is evaluated and
forwarded as void. Cloning a closure does not snapshot its mutable captures.

An explicit clone preserves repeated array aliases within its result: two source
paths to one array become two paths to one cloned array, independent of the
source. Separate clone calls create separate graphs. The backend uses one memo
for the whole clone, including arrays reached through readonly/writable handles,
struct fields and active union payloads. Ordinary Nov transfers preserve those
aliases by sharing handles; cloning explicitly detaches the reachable array graph.

```nov
let source: []int = [1, 2]
let mut detached: []mut int = @clone(source)
detached[0] = 9
@assert(source == [1, 2])
let readonly: []int = @clone(detached)
```

A fresh top-level array clone can take `[]mut T` or `[]T` from its expected
annotation. Nested child types stay invariant: cloning `[][]int` cannot produce
`[][]mut int`, nor does cloning `[][]mut int` produce `[][]int`.
References are rejected with `unsupported_borrow`, including in generic
callbacks and unevaluated type queries. Use `@clone(p.*)` to clone the borrowed
value explicitly; cloning does not extend a borrow or duplicate exclusive access.
`@TypeOf(@clone(expression))` validates the operand without running its effects.

Ordinary assignments, arguments, returns and captures share stable array handles.
Explicit cloning is the array-detachment boundary; `@clone(view)` materializes
an owned array and recursively detaches its elements. Cloning does not clone
strings or closure environments.
See [`tests/clone.nov`](tests/clone.nov) and `zig build test-cli-clone`.

### Minimum and maximum

`@min` and `@max` accept one array `[]T`, or at least two values of the exact
same type `T`, and return `T`. Numeric literals use ordinary contextual inference;
there is no implicit conversion between differently typed values. Builtin ordering
supports integers and floats. Structs, unions and enums require an accessible
`@[operator(.less_than)]` hook whose underlying operand signature is exactly
`(T, T) -> bool` (each parameter may independently be `&T`); a mixed-type
hook alone is insufficient. Other types, including rune, bool and `str`, have no
ordering for these builtins.

```nov
let smallest = @min(9, 3, 7)  ; 3
let largest = @max([2, 8, 3]) ; 8
let byte: u8 = @min(3, 1, 2)
```

Arguments evaluate once, left to right, and are snapshotted before any comparison.
Array input retains its evaluated object handle. Static traversal protection
rejects comparator writes to the source, permits writers to cloned/unrelated
objects, and conservatively checks nested unknown hooks. Results use ordinary
shallow value semantics, including shared array fields. The reduction is a
stable left fold: min tests `candidate < best`, max tests `best < candidate`, and
false keeps the first value. Thus ties retain the first value, including signed
zero; a leading NaN remains and later NaNs are ignored. Singleton arrays perform
no comparisons, but still require an ordered element type.

Zero arguments and a single non-array argument are compile errors. An empty typed
array panics identically in all modes (`@min requires a nonempty array` or
`@max requires a nonempty array`); untyped `[]` needs an element-type context.
Readonly `@TypeOf` validates types, ordering and visibility without evaluating
arguments, comparing or panicking. Globals may reduce compile-time-known data,
but a reached user comparator requires runtime initialization in `main` or a
function called from it. See [`tests/extrema.nov`](tests/extrema.nov).

### Variables
- os type
- architecture
- support i128...
- optimization level
- safety check enabled
- current file name
- current func name
- `@line`: current line

## Attributes
- `@[deprecated]` - `@[deprecated("message...")]`
- `@[default]`: select an argument-free nominal factory with exact `() -> Owner` signature; see [Default values](#default-values).
- `@[operator(.equal)]`: customize nominal value equality with an exact `(T, T) -> bool` method; see [Operator Overloading](#operator-overloading).
- `@[pure]`: Mainly for extern functions, a [pure function](https://en.wikipedia.org/wiki/Functional_programming#Pure_functions)
             can only call pure functions but impure functions can call a pure function without issue.
- `@[extern]` / `@[extern("symbol_name")]`: declare a bodyless external C function.
- `@[packed]`
- `@[export]` / `@[export("symbol_name")]`: expose an ordinary function through the C ABI.
- `@[inline]`
- `@[noinline]`
- `@[cold]`
- `@[noreturn]`: Specify that a function can't return.
- `@[test]`: test-only top-level `() -> void` function, selected by `nov test`.
<!-- - `@[callconv]` -->
- `@[public]`

- `@[memoize]`: (?, related to pure...)
- `@[require(condition..., "optional error message")`: Ensure that the specified conditions are verified for the arguments given to a function or to a container initializer.
<!-- - `@[ensure(condition..., "optional error message")`: Ensure that the specified conditions are verified for the values returned by a function. -->

The executable subset accepts one argument-free `@[public]` on supported immutable
declarations, including types, functions, constants and re-exports. Declarations and
methods are file-private by default, with identical rules for file and named imports.
`@[private]` is unsupported; omit the attribute instead. Argument-free `@[noreturn]`
on ordinary functions and methods may be combined with `@[public]` where supported.
Duplicate attributes, arguments, invalid placements and unknown/unsupported
attributes diagnose. The `extern` and `export` forms described below are supported
and do not imply `@[public]`. `@[test]` is supported under the separate
[test-only declaration rules](#testing-nov-code). `@[stringify]` and
`@[operator(.equal)]` and `@[default]` are supported under their method-specific
rules. Other entries in this list remain design proposals.

Future direction (proposal only): compiler-recognized protocols may eventually be
replaced or generalized by a Rust-like trait system for extensibility, including
user-defined annotations. No trait syntax or implementation has been approved;
user-defined annotations are not supported today.

### C function exports

```nov
@[export]
let add: (a: i32, b: i32) -> i32 = a + b

@[export("api_invert")]
let invert: (value: bool) -> bool = !value
```

The C symbols are exactly `add` and `api_invert`, with no Nov prefix, suffix or
module mangling. The optional argument must be one ordinary string literal;
escapes are decoded, but interpolation and computed names are unsupported. Export
names must be nonreserved ASCII C11 identifiers. C keywords, C11 library names
(including functions such as `sin` even when their header is not included),
`main`, leading underscores, backend namespaces and generated local names (`pN`,
`vN`, `nov_frame`, `nov_roots`, `nov_target`) are rejected. Duplicate symbols across
loaded files diagnose with a note to the first declaration. Exact collisions with
other generated function names are rejected before any C is returned.

Exports are limited to immutable, ordinary top-level function declarations with
bodies. Parameters/results may be `bool`, `f32`, `f64` or 8/16/32/64-bit signed/unsigned integers;
results may also be `void`. Canonical aliases are accepted, including pointer-sized
`int`/`uint`. The C types are `bool` (include `<stdbool.h>`) and the corresponding
`intN_t`/`uintN_t` (include `<stdint.h>`); native integers match `intptr_t`/`uintptr_t`
on the native target. `f32` and `f64` map to C `float` and `double` respectively;
`float` follows its target-width alias. Calls use the C compiler's ordinary C calling convention.
References, runes, strings, arrays, ranges, enums, records/unions, function values, wider integers,
methods and generic exports are not supported as foreign ABI declarations.

`@[public]` controls **Nov import visibility**; export controls the **foreign symbol**.
Neither implies the other. Use both when both APIs are intended. `@[noreturn]` may
combine with export for a void-returning function. Unreferenced exports are retained
in emitted C, and internal calls/function values refer to the exact exported symbol.
Other generated mangled symbols are implementation details, not a stable foreign API.

[`tests/exports.nov`](tests/exports.nov) and its
[C caller](tests/exports.c) demonstrate scalar exports and a private Nov struct
behind scalar wrappers. Build/run commands are in the Nov file's opening comments.
The separate-translation-unit example is tested at `-O0` and `-O3`.

Foreign calls use the `extern` annotation below. Pointers, callbacks, generated
headers, shared-library packaging and DLL export-list support remain deferred. Managed values cannot cross the ABI;
the existing runtime remains single-threaded. Automatic library teardown and
concurrent foreign entry are not provided. Panics remain process-terminating;
exports do not turn them into recoverable C errors.

### Calling external C functions

```nov
@[extern]
let abs: (value: i32) -> i32

@[extern("c_max_i32")]
let max: (left: i32, right: i32) -> i32

let main: () = @println(abs(-42), max(7, 42))
```

`@[extern]` uses the declaration's exact name; its optional single ordinary string
literal selects an explicit C name. Escapes are decoded; computed/interpolated
names are unsupported. Extern declarations must be immutable, ordinary top-level
function prototypes **without a body**. They cannot also carry `@[export]`.

The initial ABI is the same scalar subset as exports: bool and 8/16/32/64-bit
signed/unsigned integers, pointer-sized int/uint, `f32`/`f64` (C `float`/`double`),
and void results. The native `float` alias follows the target width. No variadics,
C-specific integer aliases, strings, references, pointers, aggregates or function-valued ABI
parameters/results are supported. Extern functions can still be called indirectly
or passed as ordinary function values inside Nov. Standard C function names such
as `abs` and `putchar` are accepted; C keywords, emitted-header macros/types and
backend-reserved names are rejected.

**These declarations are trusted FFI contracts.** Match the real C signature,
calling convention and target exactly: Nov `int` is pointer-sized, not C `int`.
On the supported native platforms the example's `i32` matches C `int`. Nov checks
its own declarations, not arbitrary linked C implementations. C undefined behavior
and external side effects are not made safe by Nov's arithmetic or memory rules.
A matching `@[noreturn]` extern declaration is allowed for a void result, but its
C implementation must actually never return.

Repeated declarations of one C symbol must have the same canonical signature and
`noreturn` annotation, including across imports and when matching a Nov export.
Extern does not grant Nov import access: add `@[public]` when another Nov file
should call it. An extern prototype cannot serve as the program's root `main`.

[`tests/extern.nov`](tests/extern.nov) calls libc plus the custom provider
in [`tests/extern.c`](tests/extern.c); compile/run instructions are comments
in the Nov file. Emit program C and link the provider with a C compiler. Missing
referenced symbols fail at C link time; an unused prototype needs no provider.
`nov build`/`nov run` can call functions already provided by the normal C link, but
do not yet accept extra C objects or library flags. Library mode also accepts
extern-only modules and emits declarations without a process main.

### Non-returning functions

`@[noreturn]` is a function annotation, **not a type**. Annotated functions must
have return type `void`, either explicit or omitted. They cannot contain an
explicit `return` or complete normally. Panic, direct annotated calls, and
unconditional loops without an owned exit can satisfy this guarantee.

```nov
@[noreturn]
let fail: (message: str) -> void = {
    @panic(message)
}

let require: (valid: bool) -> uint = {
    if valid { @as(uint, 1) } else { fail("invalid input") }
}
```

A direct call to an annotated function is terminal: it contributes no continuing
value to an `if`/`match` merge, skips later operand/argument effects, and makes
following statements unreachable. Terminal loop conditions are tracked too;
loop-local `break` and `continue` retain their ordinary control targets.

The guarantee belongs to the declaration, not the function type. Ordinary function
values keep their `(...) -> void` signature and erase the annotation; indirect
calls are conservatively treated as possibly completing. Annotated C functions
use `_Noreturn`; function-pointer typedefs remain ordinary void-returning types.

Attributes can be set only on top level / container declarations

## Visibility
Declarations and methods are **file-private by default**:

- No attribute: accessible only within the defining file, not merely its container.
- `@[public]`: accessible from other files that can access the declaration or type.

These rules are identical for file imports (`@import("result.nov")`) and named
imports (`@import("std")`). There is no `@[private]` attribute.

Aliases and re-exports do not bypass access checks. Public wrappers can call private
helpers in their defining file, and a public type alias can intentionally expose a
private local type without exposing its unmarked methods. Returning or passing a
value does not grant access to its private methods. Checks cover static and receiver
calls, function-value extraction, printing and interpolation (an explicit
`@[stringify]` converter must also be `@[public]` for cross-file use; a private hook
prevents structural fallback). Fields and union variants do not support visibility
attributes.

Migration: add `@[public]` to declarations and methods used across files; remove any
`@[private]` attributes. A public type does not automatically make its methods public.

## Comptime

**Accepted design; implementation explicitly deferred.** `#` denotes explicit
compile-time arguments, not inferred generic type variables (which use backticks).
The parameter examples use the existing documented `name: #Type` spelling; the
alternative `#name: Type` spelling and general evaluation rules are not settled.

Type-producing declarations are conceptually functions returning `type`, not a
separate kind of generic. The compiler currently implements a restricted
container-template subset. Returning `type` does not automatically make ordinary
value parameters compile-time.

This example is invalid because `default` is a runtime parameter, while a field
default must be known when the type is constructed:

```nov
let Box: (T: type, default: T) -> type = struct {
    value: T = default,
}
```

With an explicitly compile-time `default`, this is intended to work. Using the
documented marker spelling, the future form is:

```nov
; Accepted design only; not implemented.
let Box: (T: #type, default: #T) -> type = struct {
    value: T = default,
}
```

Both the type and compile-time default contribute to constructing the returned
type. This does not add executable compile-time value parameters, nonliteral
field defaults or general type-producing function evaluation to the current
compiler. Existing `(T: type)` container-template support remains unchanged.

The broader Zig-inspired expression/block/variable/assertion forms below remain
historical proposals, not executable features or newly approved syntax.

```nov
; PROPOSAL ONLY: compile-time expression
let x = #fibonacci(10)

; comptime block
let x = #{}

; comptime variable
let mut x: #int = 0

; Accepted compile-time parameter design; implementation deferred.
let intList: (len: #uint) -> []int = ...

; comptime assertion
let assert_name = #{
    let cond = 1 == 1
    if !cond {
        @unreachable()
    }
}
```

# Inspirations
[Zig](https://ziglang.org/),
[OCaml](https://ocaml.org/),
[Rust](https://www.rust-lang.org/),
C,
[V](https://vlang.io/)
