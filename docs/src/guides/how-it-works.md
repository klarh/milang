# How Milang Works

Milang's compilation pipeline has four stages:

```bash
source.mi -> Parser -> Import Resolution -> Partial Evaluator -> C Codegen -> gcc
```

Each stage is a pure transformation of the AST, except for import resolution (which reads files and URLs) and the final gcc invocation.

`milang run --interpret` replaces the last two stages: the partially
evaluated program is evaluated directly, with the same primitive
operations the partial evaluator uses to fold constants.

## 1. Parser

The parser is indentation-sensitive — nested blocks are determined by whitespace, similar to Haskell or Python.

There are **zero keywords** in milang. Everything that looks like a keyword — `if`, `import`, `true`, `false` — is actually a function or value defined in the prelude. The parser only needs to recognize:

- **Bindings** across five annotation domains: `=` (value), `::` (type), `:~` (traits), `:?` (docs), `:!` (parse)
- **Expressions**: literals, application, operators, lambdas, records, lists, pattern match (`->`)
- **Operators**: parsed with configurable precedence (`:!` declarations can define new ones)

The output is a single `Expr` AST type with variants like `IntLit`, `App`, `Lam`, `Namespace`, `Record`, `Match`, and so on.

## 2. Import Resolution

When the parser encounters `import "path.mi"`, the import resolver:

1. **Reads the file** (local path or URL)
2. **Parses it** into an AST
3. **Recursively resolves** its imports
4. **Returns a record** of the module's exported bindings

Import types:

| Syntax | Source |
|--------|--------|
| `import "lib/utils.mi"` | Local file (relative to importing file) |
| `import "https://example.com/lib.mi"` | URL (downloaded and cached) |
| `import "/usr/include/math.h"` | C header (extracts function signatures for FFI) |

**URL security:** URL imports must be pinned with a SHA-256 hash using `import'` and a hash record. The `milang pin` command fetches imports and writes the hashes back into your source file. The hash covers the content of the import and all of its transitive sub-imports (a Merkle hash), so any tampering is detected.

**Circular imports** are handled by returning only the non-import bindings from the cycle and marking the recursive reference as a lazy thunk.

## 3. Partial Evaluator

The partial evaluator is the heart of the compiler. It walks the AST and **reduces every expression it can** given the values it knows at compile time.

Consider:

```milang,run
double x = x * 2
y = double 21
```

The partial evaluator sees that `double` is fully known and `21` is a literal, so it evaluates `double 21` at compile time. The result in the reduced AST is simply `y = 42` — the function call has been eliminated entirely.

Key techniques:

- **Strongly Connected Component (SCC) analysis** — bindings are sorted by dependency so each group can be reduced in order.
- **Unrolling recursion while it shrinks** — a recursive call is unrolled while its arguments do not grow: unrolling stops where an earlier call's arguments are embedded in the new ones (an accumulator's are; a list's tail is not), the test supercompilers use. A counter counts as growing (a call that counts to a known end was run by the interpreter, below), and a list of known length is unrolled only when it is short enough to reach its end. If the result reaches a base case, it becomes a compile-time constant; otherwise, the call is left as runtime code.
- **Inlining by what folds** — a large function's call is inlined when its body folds on the arguments known at the call (the code a match on one drops, the fields read of it), as GHC's simplifier measures, or when all it is given is known, or a function it uses. Otherwise it stays a call.
- **Constant calls run by the interpreter** — a recursive call whose arguments are all known is first run by the interpreter, within an allocation budget, and replaced by its result when that is plain data. So is a call of a large function (a compiler, given what it compiles: a shader from its function), when its result is small; `reflect` inside it reflects the function it was given. The program then holds the result (the shader's text), not the code that computed it. When such a call fails with the program's error (a shader compiler refusing its function), the compiler warns of it: the call would fail the same way when the program runs it. Such a call may allocate 16 GiB (the interpreter allocates gigabytes a second), and a binding's calls 64 GiB in all (each binding has its own, so what one spends does not decide what another may); one that needs more is left to the program, which runs it when it runs, and the compiler warns of that too. `MILANG_COMPILE_EFFORT` scales these (2 doubles them; 0 turns compile-time evaluation off). A function that reflects a function given to it is inlined even where its other arguments are not known (a kernel's buffers), so that `reflect` has the function at compile time. `comptime x` and `runtime x` say what you want computed at compile time or not, and `milang --explain` shows where compile time went: see [Compile Time](../language/compile-time.md).
- **Environment threading** — the evaluator carries a map of known bindings. When a binding's value is fully determined, it's substituted into all uses.

The partial evaluator **is** the optimizer. There is no separate optimization pass. Any abstraction that is fully known at compile time — constants, configuration, helper functions applied to literals, record construction — is resolved to a value before code generation.

## 4. C Code Generation

The code generator takes the reduced AST and emits a single, self-contained C file. This file includes:

- **An embedded runtime** — an arena allocator, a tagged union value type (`MiVal`), environment chains, a garbage collector, and built-in functions.
- **Garbage collection** — values are allocated from an arena, and a copying collector moves what is still reachable to a fresh one, by generations: values that lived through a collection are old and stay where they are until the old part has grown to four times what the last full collection kept. It calls finalizers on managed FFI pointers no longer reachable (see [the standard library](../language/stdlib.md#memory-management) for the settings).
- **Tagged unions** — every runtime value is a `MiVal` with a `tag` (`MI_INT`, `MI_FLOAT`, `MI_STRING`, `MI_CLOSURE`, `MI_RECORD`, etc.) and a payload.
- **Tail-call optimization** — `tail` calls are compiled to `goto` jumps, so recursive functions run in constant stack space. Tail calls through function values return a pending call to their caller, which makes it in a loop (a trampoline).
- **Closures** — functions that capture variables are represented as a code pointer plus an environment chain of bindings.

### Numeric code without the heap

A function that only computes with numbers, and with records of numbers,
also gets a copy (a *worker*) over plain C values: `int64_t`, `double`, and
a C struct for a record, passed by value. A worker allocates nothing, so it
neither makes garbage nor waits for the collector, and the C compiler can
keep its values in registers. The function tries its worker first, whenever
its arguments are of the worker's types, and runs its ordinary code when
they are not or when the worker cannot finish: an integer that outgrows 64
bits (the program's bignums), a division by zero, a case no alternative
matches, `floor` of a float too large for an `Int`. The result is the same
either way, only slower in the second case.

What a worker can compute:

- integers and floats, their arithmetic and comparisons, `if` and `case`
  on them;
- records of numbers (`(x = 1.0; y = 2.0)`, as a struct), reading their
  fields, and tagged unions of them (`Just v` or `Nothing`, a type's
  variants, as a struct with a tag), matched by `case` with constructor
  patterns, literals and guards;
- `float`, `floor`, `ceil`, `round`, `bitAnd`, `bitOr`, `bitXor` and
  std/math's functions (`sqrt`, `sin`, `pow`, ...);
- calls of other functions that have workers, and of itself, with loops
  for tail calls.

Parameter types are guessed from the calls the compiler sees, and the
types of names a local function uses from around it from their values. A
loop inside code that cannot have a worker as a whole (`main`, a function
that also prints) gets one of its own. A recursive function passing a
function on to itself unchanged (`sumRange f lo hi acc = ... sumRange f
(lo + 1) hi (acc + f lo)`) is copied for each lambda it is called with, so
that the loop calls no closure and can have a worker too.

Strings, lists and closures stay on the heap. For numeric data in bulk,
milang-bits' `ndarray` keeps it in C memory, outside the collector's heap,
and `packed` in one string rather than a value for each number.

The generated C compiles with `gcc` (or `clang`) and links against the standard C library:

```bash
gcc output.c -o program
```

A large program's C is compiled on every processor at once. With GCC (10
or later), milang passes `-flto=auto`, which splits the one file's work
into parts compiled in parallel. With another C compiler (clang, or emcc
for `--target web`), milang writes the program as several files instead,
each a share of its functions with a header declaring the rest, compiles
them at once, and links them. (A program that includes C headers stays
one file: a header may define functions, which every file would define.)
`MILANG_C_SPLIT=0` keeps one file;
`MILANG_C_SPLIT=1` splits every program, in as many parts as it can (to
test the split).

`milang run` keeps the binaries it compiles in a cache (`~/.cache/milang/bin`
on Linux): running a program again whose C is the same (with the same C
compiler, flags, FFI sources and headers) starts the cached binary without
compiling. The cache keeps the 256 programs used last. `--no-cache`, or
`MILANG_NO_BIN_CACHE=1`, compiles afresh.

Each imported module is reduced on its own when it is loaded, with its own
prelude, and kept reduced in a second cache (`~/.cache/milang/modules` on
Linux): a compilation importing a module reduced before, by the same
milang, for the same target and with the same `MILANG_INLINE` and
`MILANG_COMPILE_EFFORT`, loads it reduced rather than reducing it again. A
module is cached with what reducing it noted, and that is replayed when it
is loaded: `--explain` reports the work, the warnings for calls that
failed or ran out of budget at compile time are the same, and the work
counts against the compilation's budget as it did when it was reduced, so
a program compiles the same way from the cache as without it. The cache
keeps 1 GiB, the modules used last. `--no-cache`, or
`MILANG_NO_MODULE_CACHE=1`, reduces every module afresh;
`MILANG_DEBUG_MODULE_CACHE=1` prints what each module's loading took.

`milang run` also notes the files each build read (the program, its imports, FFI
headers and the C beside them). When none of them has changed since, and
the same milang runs it the same way from the same directory, the cached
binary starts at once, without reading or reducing the program. A build
that printed warnings is not noted, so they are shown on every run.

## The Key Insight

Because the partial evaluator runs at compile time, **high-level abstractions often have zero runtime cost**. A chain of helper functions, a configuration record, a computed lookup table — if the inputs are known at compile time, none of that code exists in the generated binary. Only expressions that depend on runtime values (IO, user input, command-line arguments) survive into the emitted C.

## Debugging the Pipeline

Two compiler commands let you inspect intermediate stages:

- **`milang dump file.mi`** — shows the parsed AST before import resolution. Useful for checking how the parser interpreted your syntax.
- **`milang reduce file.mi`** — shows the AST after partial evaluation. This is what the code generator sees. Use it to verify that compile-time computation happened as expected.

```bash
./milang dump myfile.mi    # parsed AST
./milang reduce myfile.mi  # after partial evaluation
```

For tuning the partial evaluator, `MILANG_STATS=FILE` appends a measurement
of each function in the program, before reduction, to `FILE` as TSV: its
size, its parameters, how often it is named in the program, how many
bindings share its name (its uses are counted by name, so they are its own
only when that is 1), and how often its body calls itself.
`MILANG_DEBUG_CONST_EVAL=1` reports each call run by the interpreter at
compile time and what it allocated.
