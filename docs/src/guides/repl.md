# REPL

The milang REPL (Read-Eval-Print Loop) runs code as you type it: expressions
show their values, definitions are kept for what you type next, and `world`
is there for effects.

## Starting the REPL

```bash
milang repl
```

You'll see a `λ>` prompt. Type an expression and press Enter to see its
value:

```text
λ> 2 + 3
5
λ> "hello" + " " + "world"
"hello world"
λ> map (\x -> x * x) [1, 2, 3, 4, 5]
[1, 4, 9, 16, 25]
```

Strings are shown quoted, so `"1"` and `1` look different. Type `:q` or
press **Ctrl-D** to quit; **Ctrl-C** stops a computation that is taking too
long, and keeps the session. The arrow keys recall earlier lines, also from
earlier sessions (kept in `~/.milang_history`).

## Definitions

Definitions are kept for the inputs after them. A definition shows nothing;
type the name to see its value:

```text
λ> double x = x * 2
λ> quadruple x = double (double x)
λ> quadruple 5
20
```

The session is a block, as a function's body is, and follows the same rules
(see [Scopes](../language/scopes.md)). A value defined again is the new one
from then on, and its own right-hand side sees the one before. A function
defined earlier keeps the value it saw:

```text
λ> x = 3
λ> f y = y * x
λ> x = x + 1
λ> x
4
λ> f 5
15
```

A function's definitions are one function: a second `->` match without a
catch-all extends the first, and any other second definition replaces it,
which the REPL warns of.

## Definitions over several lines

A line ending in `=`, `->`, `\`, an operator or an open bracket starts an
input of several lines, ended by an empty line:

```text
λ> area s = s ->
..   Circle = 3.14 * s.r * s.r
..   Rect = s.w * s.h
..
λ> Shape = {Circle r; Rect w h}
λ> area (Rect (w = 2; h = 5))
10
```

## Effects

The session is the body of a `main`, and `world` is its parameter: what a
program's `main` may do, the REPL may do, with the capabilities passed
explicitly in the same way.

```text
λ> world.io.println "hello"
hello
λ> line = world.io.readLine "name? "
name? Ada
λ> line
Just (val = "Ada")
```

Each input runs once. What a definition computed is kept as its value, so
`line` above is the line that was read, and reading it later reads nothing
again. (A value that is not plain data, such as a record holding a function,
is kept as written instead; when that would run an effect again, as for a
function made from `world`, it is not kept, and the REPL says so.)

## Imports

```text
λ> l = import "std/list"
λ> m = import "mymodule.mi"
```

Paths are relative to the directory the REPL was started in, as they are
to a program's file.

## Commands

| Command | |
|---|---|
| `:env` | the names defined so far |
| `:load FILE` | add a file's definitions (all but its `main`) |
| `:reset` | forget all definitions |
| `:help` | the commands |
| `:q` | quit |

## In a browser

The [Try milang](../try.md) chapter is this REPL in the page: the compiler,
built for WebAssembly, compiling for the web target. `world` there is what
a page's program has (`world.io.println` prints; files, processes and
`readLine` are compile errors), and imports of the standard library work,
but not of C headers, URLs or git repositories. The book's examples run the
same way: each one with its output has a ▶ button.

## How it works

Each input is added to the session, and the session is compiled as a
program's `main` is: the same parser, imports, type and capability checks
and partial evaluator as `milang run --interpret`, then run by the
interpreter. So what the REPL accepts, a program's `main` accepts, and the
other way around; an input with an error is not added. Each value an input
defines is kept as a constant afterwards (a literal of what it computed),
which is how effects run once. A value too large to keep as a literal (more
than about 20,000 parts) is kept as written and computed again when it is
needed.
