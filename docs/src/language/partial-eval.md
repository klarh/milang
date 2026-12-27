# Partial Evaluation

Partial evaluation is milang's core compilation model. There is no separate
optimisation pass — the compiler itself evaluates every expression whose inputs
are known at compile time and emits C code only for what remains. The result is
that high-level abstractions (helper functions, configuration records, computed
constants) often carry **zero runtime cost**.

## How it works

When the compiler processes a binding it walks the expression tree with a
recursive reducer (`reduceD`). At each node it checks whether the operands are
*concrete* — literal integers, floats, strings, lambdas, or records whose
`fields` are themselves concrete. If they are, the expression is evaluated
immediately and replaced by its result. If any operand is unknown (a function
parameter, an IO result, etc.) the expression is left as *residual code* for
the C back-end to emit.

```milang
-- Fully reduced at compile time:
x = 6 * 7              -- becomes: x = 42
f a = a * 2
y = f 21                -- becomes: y = 42

-- Stays as residual code (parameter unknown):
double a = a * 2        -- emitted as a C function
```

### SCC dependency analysis

Bindings are sorted into *strongly connected components* so that each group is
reduced in dependency order. Mutually-recursive bindings land in the same SCC
and are handled together.

### Depth-limited recursion

Recursive functions are unrolled only when every argument is concrete, and
reduction is capped at a fixed depth (128 steps). This prevents the compiler
from looping on unbounded recursion while still collapsing finite recursive
computations at compile time.

### Evaluating constant calls

A call to a recursive function whose arguments are all concrete (parsing a
constant JSON string, building a lookup table, `fib 20`) is first run by the
interpreter (the same one as `milang run --interpret`), which is much faster
than unrolling it symbolically. Its result replaces the call when it is plain
data: numbers, strings, records and lists. The call is left to run at run
time, as written, when:

- it depends on the world or on C functions;
- it fails (the reducer then handles the call as it would without this
  step, so errors are reported exactly as before);
- it needs more than a fixed amount of work: about 400 MB of allocation per
  call and 8 GB per compilation. A function that runs out is not tried
  again. The limit counts allocation rather than time, so a program always
  compiles the same way;
- the result is too large to be worth writing into the program.

Set `MILANG_NO_CONST_EVAL=1` to turn this off, and
`MILANG_DEBUG_CONST_EVAL=1` to print each evaluation and what it cost.

## Zero-cost abstractions

Because the reducer runs before code generation, any abstraction that is fully
known at compile time disappears entirely from the output:

```milang,run
-- Configuration record — reduced away at compile time
config = (width = 800; height = 600)
pixels = config.width * config.height
```

The binding `pixels` is reduced to the integer `480000` before any C code is
generated. No record allocation, no field lookup — just a constant.

## Inspecting the reducer output

milang ships two commands for inspecting what the compiler sees:

```bash
milang dump file.mi      -- parsed AST (before reduction)
milang reduce file.mi    -- AST after partial evaluation (what codegen sees)
milang reduce --own file.mi  -- the same, the file's own bindings only
```

Comparing the two on the same file shows exactly which expressions were
collapsed and which remain as residual code. This is the primary tool for
understanding compile-time behaviour.

## What stays as residual code

Anything that depends on a value unknown at compile time is left for the C
back-end:

```milang
main world =
  line = world.io.readLine ""  -- runtime IO — cannot reduce
  world.io.println line       -- emitted as C call
```

Function parameters, IO results, and any expression transitively depending on
them are residual. Everything else is reduced.

<!-- Sized types and partial evaluation

When the reducer encounters expressions involving sized numeric types the
following notes explain the current behaviour and constraints:

- The width argument to `Int'`, `UInt'`, or `Float'` must be a compile-time
  constant. The reducer requires concrete `n` values to reason about types;
  expressions like `Int' (4 * 8)` will reduce to `Int' 32` when the arithmetic
  inside the type expression is concrete.

- Type aliases such as `Int = Int' 0` are treated as syntactic sugar and are
  resolved during reduction; they do not remain at runtime.

- Sized types are both type-level annotations and value constructors. The
  reducer performs width-aware arithmetic: fixed-width types (`Int' 8`, etc.)
  clamp/wrap at their specified width, while arbitrary-precision types
  (`Int' 0`, bare integers) use Haskell's unbounded `Integer` type.

-->

