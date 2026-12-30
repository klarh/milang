# Compile Time: Writing for the Partial Evaluator

milang computes at compile time everything it can (see
[Partial Evaluation](./partial-eval.md)). Usually that is what you want: a
table, a configuration or a shader is computed once, by the compiler, and
the program holds the result. It also means that how you write a function
decides how long the program takes to compile, and what is left for it to
do when it runs. Like the difference between `foldl` and `foldl'` in
Haskell, these are a few habits worth learning, and two functions,
`comptime` and `runtime`, for saying what you want instead of hoping for it.

## Seeing what compile time went to

`milang --explain run file.mi` (or `compile`) reports where reducing the
program went, binding by binding, slowest first:

```text
explain: reducing took 4.66 s (loading, C generation and the C compiler are not counted); by binding, slowest first:
  termKs  2.93 s
      ran at compile time: 3 of 3 calls (5.38 GiB allocated; /, scene.kernel)
      unrolled: go to depth 1, halves to depth 1
  roundedMesh  0.06 s
      ran at compile time: 4 of 4 calls (0.00 GiB allocated; _range_acc, +)
      unrolled: fold to depth 6
      left for the program: fold (unrolling stopped: its arguments grow, ...)
```

- **ran at compile time**: calls whose arguments were all known, run by the
  interpreter, and what they allocated (the interpreter allocates gigabytes
  a second: this is where long compiles usually are);
- **unrolled**: recursive functions the compiler stepped through on values
  it knew;
- **left for the program**: what it started to compute and stopped, and why.

A binding's time is its own: not that of the bindings it uses, which are
listed themselves. In an editor, the language server (`milang lsp`) shows
the same as a hint at the end of each binding's first line, when the binding
took a tenth of a second or more.

## comptime and runtime

`comptime x` is `x`, computed at compile time, or a compile error saying why
it cannot be:

```milang,run
sq x = x * x
table = comptime (map sq (range 0 8))
total = comptime (fold (\acc i -> acc + i % 7) 0 (range 0 20000))
```

What the reducer does not fold, `comptime` hands to the interpreter, with a
budget of its own (16 GiB of allocation). `comptimeWith (effort = n) x`
gives it n times as much. It refuses what is known only when the program
runs, and names it:

```milang,error
main world =
  k = len world.argv
  world.io.println (comptime (k + 1))
  -- error: comptime: needs what is known only when the program runs: k
```

Use `comptime` where computing at compile time is the point (a lookup
table, a parsed configuration, generated code): a change that would leave it
to the program is then an error, not a slower program.

`runtime x` is `x`, taken as not known at compile time: the compiler does
not look into it, so nothing that depends on it is folded, unrolled or run
at compile time. The program computes it when it runs, with the same result:

```milang,run
count n = fold (\acc i -> acc + i) 0 (range 0 n)
later = count (runtime 1000)
now = count 1000
```

`now` is the number 499500 in the program; `later` is a loop the program
runs. Use `runtime` where computing at compile time costs more than it
saves: a large loop over a known bound, data that is bigger written into
the program than computed (a mesh, a long list), or a benchmark, whose
input should be the program's to work through (`fib (runtime 35)`). On a function, `runtime f`
keeps its calls calls: `f` is not inlined where it is used.

Neither has an effect, and neither changes what a program computes: only
when.

## Writing for the partial evaluator

**Put what is known first.** A function's parameters known at compile time
(a configuration, a table, a function to apply) are best first: `render cfg`
is then specialised once, for `cfg`, and what remains is a small function the
program calls with the rest.

```milang
-- cfg known, pixels not: render cfg is computed once
render cfg pixel = ...
draw = map (render config) pixels
```

**One recursive call a step.** A recursive function the compiler can step
through (its arguments known) is unrolled while its arguments shrink. A
function calling itself in both branches of an `if`, with a bound known only
when the program runs, is the expensive shape: each step doubles the work
there is to try. Prefer one recursive call a step, or a `fold` over a
`range`:

```milang
-- two calls a step, bound at run time: costly to try at compile time
go j c = if (j >= n) c (if (ok j) (go (j + 1) (c + 1)) (go (j + 1) c))
-- one call a step
go j c = if (j >= n) c (go (j + 1) (if (ok j) (c + 1) c))
```

**Use the library's loops.** `fold`, `map`, `filter` and `range` are what
the compiler is best at, whether their lists are known or not. A list built
up by hand in an accumulator, over a long known list, is unrolled only as
far as it is short (and then left to the program).

**Large functions given functions are copied.** A function given a function
it calls is inlined at each call, so that it can be specialised for it. That
is usually what you want (`map` with a lambda costs nothing), but a large
function taking a callback, called from many places, is copied to each of
them: give it the callback once (`process = makeProcessor handler`), or
write `runtime handler`.

**Bulk data: decide where it lives.** A mesh or a long list computed at
compile time is written into the program as literals. That makes the program
larger (and its C slower to compile) in exchange for not computing it when
the program starts. `comptime` says you want that; `runtime` says you do not.

## Limits

What the compiler runs or unrolls on its own has budgets, so that a program
always compiles in bounded time:

- a call run by the interpreter may allocate 400 MB (a recursive function's)
  or 16 GiB (a large function given known arguments, such as a shader
  compiler); each binding's calls 64 GiB in all, and the program's 256 GiB;
- recursion is unrolled while its arguments shrink, to a depth of 16.

What runs out is left for the program, which computes it when it runs, and
the compiler warns of a large function it could not finish.
`MILANG_COMPILE_EFFORT=2` doubles the budgets (`0` turns running calls at
compile time off). `comptime` is the exception: what it is given must be
done, so it has a budget of its own and fails when it is not enough.
