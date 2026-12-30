# Open Function Chaining

Milang supports **open function chaining** — when you redefine a function
that uses pattern matching (the `->` arrow), your new alternatives are
automatically prepended to the existing definition. The previous definition
becomes the fallback for values that don't match your new patterns.

This is milang's answer to typeclasses: no new syntax, no special declarations.
`Just` define the same function again with new patterns.

## How It Works

When a binding is redefined in the same scope and the new definition uses
pattern matching (`->`) **without a catch-all wildcard** (`_`), the compiler
chains the two definitions together. The new alternatives are tried first;
if none match, the old definition handles the value.

If the new definition **includes** a catch-all wildcard, it fully replaces
the old definition — the catch-all means "I handle everything."

Only functions chain. A plain value that happens to reuse a name
(`v = x -> 1 = "one"` inside a block, with an outer `v`) is simply a new
value that shadows the old one.

```milang
-- Base: has catch-all
describe val = val -> _ = "unknown"

-- Extension: no catch-all — chains with base
describe val = val -> Circle = "a circle"; Rect = "a rectangle"
```

Now `describe (Circle 5)` returns `"a circle"` and `describe 42` falls
through to the base, returning `"unknown"`.

## Extensible Builtins

Three core prelude functions are designed to be extended this way:

### `truthy`

`truthy` is the universal boolean coercion point. It is called internally
by `if`, guards, `not`, `&&`, and `||`. The prelude default treats `0`,
`0.0`, `""`, `False`, `Nil`, and `Nothing` as falsy (returns `0`);
everything else is `truthy` (returns `1`).

Extend `truthy` to teach the language how your types behave in boolean
contexts:

```milang,run
Result = {Err msg; Ok val}
truthy val = val -> Err = 0; Ok = 1

main world =
  world.io.println (toString (if (Ok 42) "yes" "no"))
  world.io.println (toString (if (Err "oops") "yes" "no"))
  world.io.println (toString (not (Err "fail")))
```

### `toString`

`toString` converts values to their string representation. The prelude
handles `True`, `False`, `Nil`, `Nothing`, and `Just` symbolically, then
falls through to `_toString` (the C-level primitive) for ints, floats, and
strings. Extend it for your own types:

```milang,run
Pair = {Pair fst snd}
toString val = val -> Pair = "(" + toString val.fst + ", " + toString val.snd + ")"

main world =
  world.io.println (toString (Pair 1 2))
  world.io.println (toString (Pair "hello" True))
```

### Operators

The arithmetic and comparison operators, `+ - * / % ** == /= < > <= >=`,
are open functions over the primitives. An extension (a match with no
catch-all) handles your types, and everything else, numbers and strings
included, still goes to the primitive:

```milang,run
V = {V x y}
(+) a b = a -> V = V (a.x + b.x) (a.y + b.y)
(==) a b = a -> V = a.x == b.x && a.y == b.y

main world =
  world.io.println (toString (V 1 2 + V 3 4))
  world.io.println (toString (V 1 2 == V 1 2))
  world.io.println (toString (2 + 3))
  world.io.println (toString (fold (+) (V 0 0) [V 1 1, V 2 2]))
```

As with other names, an extension is in effect in its own scope: in the
file (and the prelude functions used there, like `fold` and `sum`) or the
block that defines it. Another module sees it only by importing it, as
`{(+)} = import "vec.mi"`; a module's own definitions use it either way.

An extension that only matches constructors costs nothing where the
compiler knows the operands are numbers: those uses compile to the
primitive. Where it doesn't know, the program checks at run time.

### Your own open functions

Any function can be open, not just the prelude's. Here `eq` starts as
structural `==`, and a second definition adds a case for cards (equal when
their ranks are), falling back to the first for everything else:

```milang,run
Card = {Card rank suit}
eq a b = a == b
eq a b = a -> Card = a.rank == b.rank

main world =
  world.io.println (toString (eq (Card 10 "H") (Card 10 "S")))
  world.io.println (toString (eq 3 4))
```

An extension can match a different parameter from the definition it
extends. Its alternatives are tried first, and the whole earlier
definition is the fallback. Here the second definition matches `a` and the
third matches `b`, so a `Sym` on either side is handled, and the latest
extension wins when both are:

```milang,run
E = {Sym name}
add a b = a + b
add a b = a -> Sym = "left " + a.name
add a b = b -> Sym = "right " + b.name

main world =
  world.io.println (add (Sym "x") 1)
  world.io.println (add 1 (Sym "y"))
  world.io.println (toString (add 1 2))
```

## Scope Chaining

Open chaining works across scopes. A redefinition inside a function body
(a `With` block) chains with the outer scope's definition, not just
same-scope duplicates. Multiple levels of chaining compose naturally:

```milang,run
Result = {Err msg; Ok val}
truthy val = val -> Err = 0; Ok = 1

main world =
  Severity = {Low; High}
  truthy val = val -> Low = 0; High = 1
  -- truthy now handles Result, Severity, AND all prelude types
  world.io.println (toString (truthy (Ok 1)))
  world.io.println (toString (truthy (Err "x")))
  world.io.println (toString (truthy High))
  world.io.println (toString (truthy Low))
  world.io.println (toString (truthy Nothing))
```

## Writing Extensible Functions

To make your own functions extensible, follow this pattern:

1. **Define a base** with a catch-all wildcard — this provides default behavior.
2. **Extend without a catch-all** — your new alternatives are prepended; the base stays as fallback.

```milang,run
-- Base definition (has catch-all)
describe val = val -> _ = "something"

-- Extension (no catch-all — chains)
Shape = {Circle radius; Rect width height}
describe val = val -> Circle = "a circle"; Rect = "a rectangle"

main world =
  world.io.println (describe (Circle 5))
  world.io.println (describe (Rect 3 4))
  world.io.println (describe 42)
```

If you include a catch-all in an extension, it fully replaces the base —
use this when you genuinely want to override all behavior.

## Replacing a name

A definition that is not an extension (not a `->` match, or one with a
catch-all) replaces the name for the whole file or module, including the
helpers it is built from. Two mistakes this makes easy are reported as
warnings (the program still compiles):

- A helper that meant the prelude's function calls the replacement
  instead, passing its own arguments back unchanged, so the recursion never
  finishes. For example, a module's `map f xs = _pieces f xs` whose
  `_pieces f xs` ends in `map f xs`. Give the module's function another
  name, or the helper a different way to do the work. Recursion through
  the name on smaller data (an iterator's `map f rest`) is not reported.
- A name imported with `{name} = import "..."` and then defined again in
  the same scope: the import is never used.
- A function defined twice in the same block of a file (its top level, or
  a block in it), the second replacing the first: the two are easy to mix
  up. (A value defined again in a block is in scope from there on: see
  [Scopes](./scopes.md); at the top level that is an error.) Only the
  file's own definitions count, so a module extending or replacing a
  function it imports, or a block shadowing an outer name, is not
  reported; neither is an extension, which chains onto the first, nor a
  name in a block that nothing there reads.
