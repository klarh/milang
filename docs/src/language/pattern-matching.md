# Pattern Matching

Pattern matching in milang uses the `->` operator to dispatch on a value's
shape. There are no keywords — `->` is an expression that evaluates the first
alternative whose pattern matches.

## Basic Syntax

Write `expr ->` followed by alternatives. Each alternative is
`pattern = body`. Alternatives can appear inline (separated by `;`) or
indented on separate lines.

Inline:

```milang,run
classify x = x -> 0 = "zero"; 1 = "one"; _ = "other"
a = classify 0
b = classify 1
c = classify 42
```

Indented:

```milang,run
classify x = x ->
  0 = "zero"
  1 = "one"
  _ = "other"
a = classify 0
b = classify 1
c = classify 42
```

Inside parentheses a match can go anywhere an expression can, for example as
an argument. Its alternatives may be on one line or on separate lines:

```milang,run
describe m = "value: " + (m -> Just = toString m.val; Nothing = "none")
area s = 2 * (s ->
  Ok = s.value
  Err = 0)
a = describe (Just 3)
b = area (Ok 5)
```

An alternative written on its own line can have a block as its body: when
nothing follows its `=`, the lines indented under it are the body, with
bindings of their own, and the last line is its value:

```milang,run
summary r = r ->
  Ok {value} =
    n = len value
    "ok, " + toString n + " bytes"
  Err {msg} = "failed: " + msg
a = summary (Ok "abc")
b = summary (Err "missing")
```

An alternative's body can itself be a match, with its alternatives indented
under it (or inline after its `->`):

```milang,run
zipSum a b = a ->
  [] = 0
  [x, ...xs] = b ->
    [] = 0
    [y, ...ys] = x + y + zipSum xs ys
c = zipSum [1, 2, 3] [10, 20]
```

A match can also be a statement of its own in a block, as `main`'s steps
often are:

```milang
main world =
  (world.fs.read.file "data.txt") ->
    Ok {value} = world.io.println value
    Err {msg} = world.io.eprintln msg
  world.io.println "done"
```

## Literal Patterns

Integers, floats and strings match by exact value:

```milang,run
describe n = n ->
  0 = "zero"
  1 = "one"
  _ = "many"
a = describe 0
b = describe 1
c = describe 99
```

Floats match the same way (`0.5 = ...`). A float pattern matches only
floats and an integer pattern only integers, so `2` does not match `2.0`;
compare with `==` in a guard to match either.

The patterns `True` and `False` match `1` and `0` as well as the
constructors, so a comparison's result can be matched by name:

```milang,run
sign n = (n > 0) ->
  True = "positive"
  False = "not positive"
a = sign 3
```

A function that tells values apart by kind should check `typeOf` first, or
a `True` alternative takes every `1`.

## Variable Patterns

A lowercase name matches any value and binds it for use in the body:

```milang,run
myAbs x = x ->
  n | n >= 0 = n
  n = 0 - n
a = myAbs 5
b = myAbs (0 - 3)
```

## Wildcard

`_` matches any value without binding it. Use it for catch-all branches:

```milang,run
isZero x = x ->
  0 = 1
  _ = 0
a = isZero 0
b = isZero 7
```

## Constructor Tag Patterns

Match on a tagged record's constructor. After matching, the scrutinee's `fields`
are accessible through dot notation:

```milang,run
Shape = {Circle radius; Rect width height}
area shape = shape ->
  Circle = 3.14 * shape.radius * shape.radius
  Rect = shape.width * shape.height
a = area (Circle 5)
b = area (Rect 3 4)
```

With named-field destructuring in the pattern, `fields` are bound directly:

```milang,run
Shape = {Circle radius; Rect width height}
area shape ->
  Circle {radius} = 3.14 * radius * radius
  Rect {width; height} = width * height
a = area (Circle 5)
b = area (Rect 3 4)
```

A field's pattern can be any pattern (`Circle {radius = 0}`), and a record
without a tag is matched by its fields in braces, so patterns nest:

```milang,run
check r = r ->
  Ok {value = {status = 0; out}} = "ok: " + out
  Ok {value = {status}} = "exit " + toString status
  Err {msg} = "error: " + msg
done = (status = 0; out = "hi")
failed = (status = 2; out = "")
a = check (Ok done)
b = check (Ok failed)
```

A pattern naming a field the value does not have does not match.

## List Patterns

Match a list by its elements. `[a, b, c]` matches a list of exactly three
elements. `[first, ...rest]` matches one or more elements, binding the `tail`:

```milang,run
xs = [10, 20, 30, 40]
result = xs ->
  [a, b, ...rest] = (first = a; second = b; rest = rest)
  [] = (first = 0; second = 0; rest = [])
```

An empty-list pattern matches `[]` (`Nil`):

```milang,run
isEmpty xs = xs ->
  [] = "empty"
  _ = "non-empty"
a = isEmpty []
b = isEmpty [1]
```

## Guards

A guard adds a condition to an alternative using `| condition` before the `=`.
The alternative only matches when both the pattern and the guard are satisfied:

```milang,run
classify x = x ->
  n | n < 0 = "negative"
  n | n == 0 = "zero"
  _ = "positive"
a = classify (0 - 5)
b = classify 0
c = classify 10
```

## Guard-Only Matching

When every alternative uses only a guard (no structural pattern), you can
write guards directly after `->`:

```milang,run
classify x = x ->
  | x < 0 = "negative"
  | x == 0 = "zero"
  | _ = "positive"
a = classify (0 - 5)
b = classify 0
c = classify 10
```

## Combined Pattern + Guard

A constructor or literal pattern can be paired with a guard:

```milang,run
Shape = {Circle radius; Rect width height}
safeArea shape ->
  Circle {radius} | radius > 0 = 3.14 * radius * radius
  _ = 0
a = safeArea (Circle 5)
b = safeArea (Circle 0)
c = safeArea (Rect 3 4)
```

## Match in Function Bindings

The `f param ->` sugar defines a function that immediately matches its `last`
parameter, avoiding an extra `= param ->` layer:

```milang,run
Shape = {Circle radius; Rect width height}
describe label shape ->
  Circle = label + ": circle"
  Rect = label + ": rect"
  _ = label + ": unknown"
a = describe "shape" (Circle 5)
b = describe "shape" (Rect 3 4)
```

## Exhaustiveness

When the compiler can determine the type of a scrutinee (e.g., from a `::` type annotation), it checks that all constructors of a union type are covered. If any constructor is missing and there is no wildcard `_` catch-all, the compiler emits a warning:

```text
warning: non-exhaustive patterns for Shape — missing: Rect
```

To silence the warning, either cover all constructors explicitly or add a wildcard branch:

```milang
area s = s ->
  Circle = 3.14 * s.radius * s.radius
  _ = 0  -- catch-all for all other shapes
```

Exhaustiveness checking only triggers when the scrutinee type is a known union type from a `::` annotation. Unannotated scrutinees without a catch-all will compile without warning but may fail at runtime if an unmatched constructor is encountered.

## Matching Maybe

```milang,run
matchMaybe m = m ->
  Just {val} = "Just(" + toString val + ")"
  Nothing = "Nothing"

main world =
  world.io.println (matchMaybe (Just 5))
  world.io.println (matchMaybe Nothing)
```
