# Metaprogramming

Milang provides two complementary operators for working with syntax at compile
time: **quote** (`#`) captures an expression as a data structure, and **splice**
(`$`) evaluates a data structure back into code. Combined with partial
evaluation these give you compile-time code generation without a separate macro
system.

## Quote: `#expr`

The `#` operator captures the *abstract syntax tree* of its operand as a tagged
record. The expression is **not** evaluated — only its structure is recorded.

```milang,run
q_int = #42
q_op  = #(1 + 2)
```

Each syntactic form maps to a specific record `tag`:

| Syntax | Quoted form |
|---|---|
| `#42` | `Int (val = 42)` |
| `#"hello"` | `Str (val = "hello")` |
| `#x` | `Var (name = "x")` |
| `#(f x)` | `App (fn = Var (name = "f"); arg = Var (name = "x"))` |
| `#(a + b)` | `Op (op = "+"; left = ...; right = ...)` |
| `#(\x -> x)` | `Lam (param = "x"; body = ...)` |

Because quoted ASTs are ordinary records you can inspect their `fields`, pass them
to functions, and build new ASTs by constructing records directly.

## Splice: `$expr`

The `$` operator takes a record that represents an AST node and evaluates it as
code:

```milang,run
ast = #(1 + 2)
result = $ast
```

Splicing a quoted literal round-trips back to its value. More usefully, you can
build AST records by hand and splice them:

```milang,run
ast = Op (op = "*"; left = Int (val = 6); right = Int (val = 7))
answer = $ast
```

## Writing macros

A macro in milang is just a function that takes and returns AST records. Because
the partial evaluator runs at compile time, macro expansion happens before code
generation — there is no runtime cost.

```milang,run
-- Macro: double an expression (x + x)
double_ast expr = Op (op = "+"; left = expr; right = expr)
r1 = $(double_ast #5)

-- Macro: negate (0 - x)
negate_ast expr = Op (op = "-"; left = Int (val = 0); right = expr)
r2 = $(negate_ast #42)
```

Macros compose — you can pass one macro's output as another's input:

```milang,run
double_ast expr = Op (op = "+"; left = expr; right = expr)
negate_ast expr = Op (op = "-"; left = Int (val = 0); right = expr)
r = $(double_ast (negate_ast #7))
```

## Pattern matching on ASTs

Because quoted expressions are records, you can pattern-match on them to
transform code structurally:

```milang
-- Swap the arguments of a binary operator
swap_op ast = ast ->
  Op {op = op; left = l; right = r} = Op (op = op; left = r; right = l)
  _ = ast
```

## Auto-Quote Parameters (`#param`)

When defining a function (or binding), prefixing a parameter name with `#`
tells the compiler to **automatically quote** the corresponding argument at the
call site. Inside the body, `$param` splices the captured AST back into code
and evaluates it. The caller writes ordinary expressions — no sigils needed.

```milang,run
-- 'if' is defined in the prelude using auto-quote params:
--   if cond #t #e = (truthy cond) -> 0 = $e; _ = $t
-- The caller just writes:
x = 10
result = if (x > 5) (x * 2) (x * 3)
```

Because the `#t` and `#e` parameters auto-quote their arguments, neither
branch is evaluated until the matching `$t` or `$e` splice runs. This is how
milang achieves lazy branching without keywords or special forms — `if` is an
ordinary user-defined function.

Auto-quote parameters work with any function, not just `if`:

```milang
-- A logging wrapper that only evaluates its message when enabled
log_if enabled #msg world = if enabled (world.io.println $msg) 0
```

Note that `world` must be threaded through explicitly: `world.io.println` requires the `world` value to be in scope, so any function calling IO must accept it as a parameter.

### How it works

1. The function definition declares `#param` — the `#` is part of the parameter
   name in the source but is stripped for binding purposes.
2. At each call site, the compiler wraps the corresponding argument in `#(...)`,
   producing a quoted AST record.
3. In the body, `$param` splices the record back into an expression and
   evaluates it in the current environment.
4. If the spliced expression contains a thunk (`~expr`), the thunk is
   automatically forced after splicing — so old-style `~` code remains
   backward-compatible.

### Relation to thunks

Auto-quote parameters are strictly more general than thunks (`~`). A thunk
delays evaluation of a single expression; a quoted parameter captures the full
AST, which can be inspected, transformed, or conditionally evaluated. For
simple conditional laziness (like `if`), the effect is the same — but
auto-quote opens the door to user-defined control flow, macros that inspect
their arguments, and other metaprogramming patterns.

## Reflect: a function's code after reduction

`#expr` captures code as written: the names in it are just names. `reflect f`
instead gives a function's code **after partial evaluation**, at compile time:
constants are folded in and the helpers it calls are inlined, so what is left
is the function itself. This lets a library compile ordinary milang functions
to something else (GPU kernels, SQL, another language) without asking its users
to write quoted code.

`reflect f` is a record with three fields:

| Field | What it holds |
|---|---|
| `code` | The function, quoted (a `Lam` record, as `#` gives) |
| `env` | A record of the values of the names `code` uses that are only known at run time, and of the constructors of the records it makes (as themselves, to make the same records) |
| `defs` | A record of the quoted definitions of the functions `code` calls that could not be inlined (recursive ones), and of those they call in turn |

```milang,run
sq x = x * x
scale = 3.0
poly a = \x -> scale * sq x + a
fact n = if (n <= 1) 1 (n * fact (n - 1))

main world =
  n = len world.argv
  world.io.println (toString (reflect (poly 2.0)).code)
  r = reflect (\x -> n * x + fact x)
  world.io.println (toString r.code)
  world.io.println (toString (fieldNames r.env))
  world.io.println (toString (fieldNames r.defs))
```

`poly 2.0` reflects with `scale`, `sq` and `a` already inlined. In the
second function, `n` is only known at run time, so its value is in `env`, and
`fact` is recursive, so its reduced definition is in `defs`. Every helper is
inlined, however large and from whatever module: an ordinary call leaves a
large function of unknown arguments as a call, but code given to another
language can only call what it has.

A library that runs the code elsewhere and gets back the fields of a record
it made (`V x y`, as `V` in a quoted call, or as a `Rec (tag = "V"; ...)`
literal) can make that record with `getField r.env "V"`: only constructors
make tagged records, and `env` has those `code` uses.

`f` must be a function known at compile time. A known function given some of
its arguments is one too: `reflect (blur img)` is the function of the rest. Reflecting a function chosen at
run time is a compile error. A function of your own can call `reflect` on its
parameter: the call is resolved where that function is used, once the
argument is known.

```milang
codeOf f = (reflect f).code
k = codeOf (\x -> x + 1)    -- Lam (param = x; body = Op ...)
```

Since `code` is an ordinary quoted function, `$r.code` splices it back.

### Keeping helpers as calls: `reflectWith`

Inlining every helper suits a target that has no functions of its own. One
that has them (a GPU, another language) can do better with a large helper
called in many places: one definition, called, rather than a copy at each
call. `reflectWith (inline = policy) f` is `reflect f`, but asks `policy`,
at compile time, about each helper `f` still calls by name: `1` inlines it
(as `reflect` does), `0` keeps its calls as calls, its reduced definition in
`defs`. The policy is given a record for each helper:

| Field | What it holds |
|---|---|
| `name` | The helper's name, as written in its module (`rotate`) |
| `def` | Its name in `defs` (a module's helper has a longer one there) |
| `size` | The size of its reduced code, in nodes |
| `calls` | How many calls of it there would be were every helper inlined: those in `code`, and those in each helper times as often as that one is called |

```milang,run
spin p a =
  c = a * a - 1.0
  s = a * 2.0 + p.x * 0.5
  (x = p.x * c - p.y * s + p.x * p.y * c * s - p.y * p.y * 0.25
   y = p.y * c + p.x * s - p.x * p.x * c * s + p.y * 0.75)
norm p = p.x * p.x + p.y * p.y
kernel p a = norm (spin p a) + norm (spin (spin p a) a)

main world =
  keepShared = \h -> h.calls < 2
  r = reflectWith (inline = keepShared) kernel
  world.io.println (toString (fieldNames r.defs))
  world.io.println (toString (fieldNames (reflect kernel).defs))
```

`spin` is called three times, so it stays a call, with its code in `defs`;
`norm` is small and inlined (as below). Each helper is asked about once, and
its answer holds for every call of it. Calls that do not stay calls:

- a call given only values known at compile time, which folds;
- a call given a function, which is inlined so that it can be specialised;
- a call the compiler had already inlined before reflection: a small helper,
  or one given values known there, in a function defined by name, and a
  module's function called from outside it (`m.helper x`). A lambda written
  in place (`reflectWith opts (\x -> ...)`) is reflected from its source, so
  all its own calls are asked about.

Recursive helpers are kept as calls, as with `reflect`, without asking. With
no `inline` option, `reflectWith ()` is `reflect`. An option other than
`inline`, options not known at compile time, or a policy that does not give
`1` or `0` is a compile error.

## Inspection commands

Two CLI commands help you understand what the compiler sees:

```bash
milang dump file.mi      -- show the parsed AST (before reduction)
milang reduce file.mi    -- show the AST after partial evaluation
```

Use `dump` to verify that quoting produces the record structure you expect, and
`reduce` to confirm that your macros expand correctly at compile time.
