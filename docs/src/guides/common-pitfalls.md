# Common Pitfalls

A guide to the most frequent mistakes and surprises in milang,
especially for developers coming from Haskell, Python, or other
mainstream languages.

## Parentheses Are Data, Braces Are Scopes

`(x = 1; y = 2)` is a record and `{x = 1; y = 2}` is a scope. They look
alike, and both give a record here, but a record's fields are computed in the
surrounding scope while a scope's bindings see each other:

```milang
x = 100
r = (x = 1; y = x)     -- (x = 1; y = 100): y is the outer x
s = {x = 1; y = x}     -- (x = 1; y = 1): y is the binding above
```

A binding's own name, outside a lambda, means the outer binding in both, so
`mkPoint x y = {x = x; y = y}` and `step x = {x = x + 1; x * 2}` use the
parameter `x`. With no outer binding of that name, it is an error.

Braces after a constructor are its argument, as after any function:
`Just {a = 1}` is `Just` holding the record `(a = 1)`, while
`Just (val = 1)` names `Just`'s field and is the same as `Just 1`.

## A Block Without a Final Expression Is a Record

A block of bindings (indented, or in braces) whose last line is a binding
returns the **record of its named bindings**. End it with a bare expression
to return that instead:

```milang
-- Returns (doubled = 14; tripled = 21)
compute x =
  doubled = x * 2
  tripled = x * 3

-- Returns 35
compute x =
  doubled = x * 2
  tripled = x * 3
  doubled + tripled

-- The body can also come first, with the local bindings indented below
compute x = doubled + tripled
  doubled = x * 2
  tripled = x * 3
```

## Line Continuation with `\`

Long expressions can be split across lines using `\` at the end of a line:

```milang
result = very_long_function_name arg1 \
  arg2 arg3
```

The `\` joins the next line to the current one, ignoring the newline
and indentation.

Inside a block, a line indented further than the statement above it also
continues that statement, so `\` is only needed after a binding's `=`
line, where deeper lines are the binding's local scope instead:

```milang
main world =
  world.io.println
    (1 + 2)
```

Statements in the same block must start in the same column.

Forgetting the `\` after a binding's line changes what the binding is,
without an error. Here `f` is `join ","`, a function waiting for its list,
and the list below it is a statement of `f`'s local scope that nothing
uses:

```milang
f x = join ","
  [x, "b"]
```

The compiler warns about a line like that: one whose value is never used
and that only computes data (a list, a record, a literal, a lambda or an
operator). End the line above with `\`, or open a parenthesis on it, to
make both lines one expression.

## `if` Is a Function, Not a Keyword

There are no keywords in milang.  `if` is a prelude function with
auto-quoted parameters (`#`):

```milang
if cond #t #e = (truthy cond) -> 0 = $e; _ = $t
```

This means:
- Both branches must be expressions (no statements or blocks)
- Both branches are provided as arguments: `if condition trueVal falseVal`
- There is no `then`/`else` keyword

```milang
-- Milang:
max a b = if (a > b) a b

-- Haskell equivalent:
-- max a b = if a > b then a else b

-- Python equivalent:
-- def max(a, b): return a if a > b else b
```

For multi-line if expressions, indent the continuation further than the
line it continues, keep the entire `if` on one line, or use with-bindings:

```milang
-- WRONG: else branch at same indent as if → parsed as separate statement
f x =
  if (x > 0) "positive"
  "non-positive"

-- RIGHT: continuation indented further than the statement
f x =
  if (x > 0) "positive"
    "non-positive"

-- RIGHT: one line
f x = if (x > 0) "positive" "non-positive"

-- RIGHT: with-bindings
f x = result
  result = if (x > 0) "positive" "non-positive"
```

## Truthiness: Integers, Not Booleans

Milang uses integers for truth values.  `1` is true, `0` is false.
`True` and `False` are constructors (tagged records), but comparisons
and `if` work with integers:

```milang
-- Comparisons return 0 or 1
3 > 2          -- 1
3 == 3         -- 1
"a" == "b"     -- 0

-- Truthy: anything non-zero, non-empty, non-Nothing, non-Nil
-- Falsy: 0, "", False, Nil, Nothing
if 42 "yes" "no"       -- "yes"
if "" "yes" "no"       -- "no"
if Nothing "yes" "no"  -- "no"

-- Convert any value to 0/1 with `truthy`:
truthy 42        -- 1
truthy ""        -- 0
truthy [1, 2]    -- 1
truthy Nothing   -- 0
```

## Not-Equal Is `/=`, Not `!=`

```milang
-- WRONG: != is not defined
x != y

-- RIGHT: use /= (same as Haskell)
x /= y

-- Also works: negate ==
not (x == y)
```

## String Concatenation Uses `+`

Unlike Haskell (`++`) or Python (implicit), milang uses `+` for both
numeric addition and string concatenation:

```milang
"hello" + " " + "world"   -- "hello world"
3 + 4                       -- 7
```

## No Mutable Variables or Loops

There are no `for`, `while`, or assignment statements.  Use recursion
or higher-order prelude functions:

```milang
-- Python:  sum = 0; for x in range(10): sum += x
-- Milang:
total = fold (\acc x -> acc + x) 0 (range 0 10)

-- Python:  result = [x*2 for x in items]
-- Milang:
result = map (\x -> x * 2) items

-- Python:  evens = [x for x in items if x % 2 == 0]
-- Milang:
evens = filter (\x -> x % 2 == 0) items
```

For iterative algorithms, use tail-recursive functions with the
with-binding pattern:

```milang
-- Iterate until condition met
loop n = if (n >= 1000) n (loop next)
  next = n + 1
```

## Lists Are Linked Lists

Milang lists are Cons/Nil linked lists, not arrays:

```milang
[1, 2, 3]    -- desugars to Cons 1 (Cons 2 (Cons 3 Nil))
```

This means:
- `head`, `tail`, cons (`:`) are O(1) — access/modify the front
- `len` is O(n) — must traverse the entire list to count elements
- `at i lst` is O(i) — must walk i links to reach element i
- `last` is O(n) — must walk to the final element
- `push` (append to end) is O(n) — must copy the entire spine
- Prepend with `:` for O(1): `x : xs`

```milang
-- SLOW: O(n²) — appends to end each iteration
build lst = fold (\acc x -> push acc x) [] items

-- FAST: O(n) — prepend then reverse
build lst = reverse (fold (\acc x -> x : acc) [] items)
```

## Imports Return Records

`import` returns a record of all top-level bindings from the imported
file.  There is no automatic namespace injection:

```milang
-- Python:  from math import sqrt
-- Haskell: import Math (sqrt)
-- Milang:
math = import "math.mi"
result = math.sqrt 16

-- To use names directly, destructure with {...}:
{sqrt; sin; cos} = import "math.mi"
result = sqrt 16
```

## Pattern Matching Uses `->`, Not `case ... of`

```milang
-- Haskell:
-- case x of
--   0 -> "zero"
--   n -> "other"

-- Milang:
x -> 0 = "zero"; n = "other"

-- Or indented:
x ->
  0 = "zero"
  n = "other"
```

Patterns use `=` to separate pattern from body (not `->` as in Haskell).

## `Maybe` Everywhere

Functions that might fail return `Maybe` (`Just val` or `Nothing`),
not exceptions or sentinel values:

```milang
head []           -- Nothing
head [1, 2, 3]    -- Just 1
at [10, 20] 5     -- Nothing (out of bounds)
toInt "abc"       -- Nothing
toInt "42"        -- Just 42

-- Unwrap with pattern matching:
result = toInt input ->
  Just n = n * 2
  Nothing = 0

-- Or use default:
n = default 0 (toInt input)
```

## Semicolons Are Field Separators, Not Statement Terminators

In records and inline scopes, `;` separates fields.  It is not a
statement terminator:

```milang
point = (x = 1; y = 2)           -- record with two fields
f x = x -> 0 = "a"; _ = "b"     -- pattern match with two alternatives
(a = 1; b = 2; c = 3)            -- three-field record
```

## No Parentheses Around Function Arguments

Unlike Python/C, function application is by juxtaposition.  Only use
parentheses to group sub-expressions:

```milang
-- WRONG (Python habit): extra parens are harmless but unnecessary
f(x)              -- works but looks odd
f(x, y)           -- WRONG: this is f applied to a tuple-like record

-- RIGHT: Haskell-style juxtaposition
f x               -- apply f to x
f x y             -- apply f to x, then apply result to y
f (x + 1) y       -- parens only to group the sub-expression x + 1
```

## Pipe Operator for Readability

Use `|>` to avoid deeply nested function calls:

```milang,run
lst = [3, -1, 4, -1, 5]
-- Nested (hard to read):
nested = toString (sum (map (\x -> x * 2) (filter (\x -> x > 0) lst)))
-- Piped (reads left to right):
piped = lst |> filter (\x -> x > 0) |> map (\x -> x * 2) |> sum |> toString
-- Over several lines: in parentheses (or with \ at the end of each line)
long = (lst
  |> filter (\x -> x > 0)
  |> map (\x -> x * 2)
  |> sum)
```

After a binding's `=`, lines indented below it are the binding's own block,
not a continuation, which is why the pipeline above is in parentheses. A
bare statement in a block continues onto lines indented past it without
either:

```milang,run
main world =
  [3, -1, 4]
    |> filter (\x -> x > 0)
    |> map toString
    |> world.io.println
```

## Lazy Bindings Need `:=`

A regular binding (`=`) evaluates eagerly.  Use `:=` for lazy evaluation
(thunked — computed on first access):

```milang
-- Evaluated immediately, even if never used
expensive = computeHeavyThing x

-- Evaluated only when first accessed
expensive := computeHeavyThing x
```

Prefix `~` creates an inline thunk:

```milang
pair = (now = compute x; later = ~(compute y))
```
