# Standard Library Reference

This page documents all functions available in the milang prelude, C builtins,
operators, and the bundled `std/` modules. Functions marked "extensible" can be extended for user-defined
types via [open function chaining](./open-functions.md).

## Types

```milang
Bool = {True; False}
List = {Nil; Cons head tail}
Maybe = {Nothing; Just val}
Result = {Ok value; Err msg}   -- returned by IO operations that can fail

-- Sized numeric type aliases (Int', UInt', Float' are primitive constructors)
Int = Int' 0        -- arbitrary-precision signed integer
UInt = UInt' 0      -- arbitrary-precision unsigned integer
Float = Float' 64   -- 64-bit floating-point
Byte = UInt' 8      -- unsigned 8-bit integer
```

<!-- Sized numeric type constructors

`Int'`, `UInt'`, and `Float'` are primitive type constructors that take a
compile-time bit-width argument (for example `Int' 8`, `UInt' 32`, `Float' 64`).
They also serve as value constructors, creating sized numeric values.

- `Int' 0` — arbitrary-precision signed integer (auto-promotes to bignum on overflow)
- `Int' n` — signed two's-complement integer of `n` bits (wraps modulo 2^n)
- `UInt' n` — unsigned integer of `n` bits (range 0..2^n-1)
- `Float' n` — floating-point with `n`-bit precision (commonly 32 or 64)

The prelude provides friendly aliases (`Int = Int' 0`, `UInt = UInt' 0`,
`Float = Float' 64`, `Byte = UInt' 8`) for convenience. All integer arithmetic
(including bare literals) automatically promotes to bignums on overflow.
Use the sized forms when precise width or FFI compatibility is required.
-->


## Extensible Functions

These functions are designed to be extended via [open function chaining](./open-functions.md) for user-defined types.

| Function | Signature | Description |
|----------|-----------|-------------|
| `truthy` | `a : Num` | Boolean coercion. Falsy: `0`, `0.0`, `""`, `False`, `Nil`. Truthy: everything else. Used by `if`, guards, `not`, `&&`, `\|\|`. |
| `toString` | `a : Str` | String conversion. Handles `True`, `False`, `Nil` symbolically; delegates to `_toString` for primitives (int, float, string). |
| `eq` | `a : a : Num` | Equality. Default falls through to structural `==`. Used by `contains`. |

## Core Functions

| Function | Signature | Description |
|----------|-----------|-------------|
| `id` | `a : a` | Identity function. |
| `const` | `a : b : a` | Returns first argument, ignores second. |
| `flip` | `(a : b : c) : b : a : c` | Flips the first two arguments of a function. |
| `not` | `a : Num` | Logical negation via `truthy`. |

## List Functions

These functions work on `List` values. Functions marked with † also work on `Maybe` via [additive type annotations](./types.md#additive-type-annotations-ad-hoc-polymorphism).

| Function | Signature | Description |
|----------|-----------|-------------|
| `null` † | `List : Num` | Returns `1` if list is `Nil` (or `Nothing`), `0` otherwise. |
| `head` | `List : Maybe` | First element wrapped in `Maybe` (`Nothing` if empty). |
| `tail` | `List : Maybe` | Tail wrapped in `Maybe` (`Nothing` if empty). |
| `default` † | `a : List : a` | Extract value or return a default. For `Maybe`: inner value or default. For `List`: first element or default. Like Haskell's `fromMaybe`. |
| `fold` † | `(a : b : a) : a : List : a` | Left fold over a list (or extracts `Maybe` value with default). |
| `map` † | `(a : b) : List : List` | Apply function to each element (or to `Just` value). |
| `filter` † | `(a : Num) : List : List` | Keep elements where predicate is `truthy` (or filter `Just` value). |
| `concat` † | `List : List : List` | Concatenate two lists (or combine two `Maybe`s, preferring first `Just`). |
| `push` | `List : a : List` | Append element to end of list. |
| `at` | `List : Num : Maybe` | Get element at index (zero-based); returns `Nothing` if out of bounds. `at'` takes index first. |
| `sum` | `List : Num` | Sum of numeric list. |
| `product` | `List : Num` | Product of numeric list. |
| `any` † | `(a : Num) : List : Num` | `1` if predicate is `truthy` for any element (or for `Just` value). |
| `all` † | `(a : Num) : List : Num` | `1` if predicate is `truthy` for all elements (or for `Just` value). |
| `contains` | `List : a : Num` | `1` if list contains element (via `eq`). |
| `range` | `Num : Num : List` | Integer range `[start, end)`. |
| `zip` | `List : List : List` | Pair corresponding elements into 2-element lists. |
| `last` | `List : Maybe` | Last element wrapped in `Maybe` (`Nothing` if empty). |
| `init` | `List : Maybe` | All elements except the `last` wrapped in `Maybe` (`Nothing` if empty). |
| `reverse` | `List : List` | Reverse a list. |
| `take` | `Num : List : List` | First `n` elements. |
| `drop` | `Num : List : List` | Drop first `n` elements. |
| `enumerate` | `List : List` | Pair each element with its index: `[[0, a], [1, b], ...]`. |
| `join` | `Str : List : Str` | Join string list with separator (in linear time: build long strings as a list of pieces and join them, rather than with repeated `+`). |
| `len` † | `a : Num` | Length of a string, list, or `Maybe` (`1` for `Just`, `0` for `Nothing`). |

## Numeric Functions

| Function | Signature | Description |
|----------|-----------|-------------|
| `abs` | `Num : Num` | Absolute value. |
| `neg` | `Num : Num` | Negation (`0 - x`). |
| `min` | `Num : Num : Num` | Minimum of two numbers. |
| `max` | `Num : Num : Num` | Maximum of two numbers. |

## String Builtins

String operations provided by the C runtime. Strings are byte sequences
(UTF-8 encoded): lengths and indices count bytes, and case mapping and
trimming only affect ASCII characters. The compiler folds these calls at
compile time with exactly the same rules. To work with characters rather
than bytes, use the UTF-8 functions in `std/string` (`codepoints`,
`fromCodepoint`, `charCount`, `chars`).

| Function | Signature | Description |
|----------|-----------|-------------|
| `strlen` | `Str : Num` | Length of a string in bytes. |
| `charAt` | `Str : Num : Maybe` | The byte at an index, as a one-byte string: `Just` when the index is in range, `Nothing` otherwise. |
| `indexOf` | `Str : Str : Num` | Byte offset of the first occurrence of a substring (`-1` if absent, `0` for `""`). |
| `slice` | `Str : Num : Num : Str` | Bytes from a start index up to (not including) an end index; indices are clamped to the string. Also works on lists. |
| `split` | `Str : Str : List` | Split by a delimiter; an empty delimiter splits into single bytes. |
| `trim` | `Str : Str` | Remove leading/trailing spaces, tabs, CRs and LFs. |
| `toUpper` | `Str : Str` | Convert ASCII letters to uppercase. |
| `toLower` | `Str : Str` | Convert ASCII letters to lowercase. |
| `replace` | `Str : Str : Str : Str` | Replace all occurrences: `replace str old new` (an empty `old` changes nothing). |
| `byteAt` | `Str : Num : Maybe` | The byte at an index as an integer (0–255): `Just` when the index is in range, `Nothing` otherwise. |
| `fromByte` | `Num : Str` | A one-byte string; the argument must be 0–255. |

## Integer and Error Builtins

| Function | Signature | Description |
|----------|-----------|-------------|
| `bitAnd` | `Int : Int : Int` | Bitwise AND. |
| `bitOr` | `Int : Int : Int` | Bitwise OR. |
| `bitXor` | `Int : Int : Int` | Bitwise XOR. |
| `error` | `Str : a` | Stop with an error message (non-strings are converted with `toString`). Reported at compile time when a top-level constant certainly reaches it. |

The bitwise operations treat integers as infinite two's complement (so
`bitAnd (0 - 6) 13` is `8`), work on integers of any size, and follow the
arithmetic rules for fixed-width values: the result takes the width of the
sized operand and wraps (`bitXor (UInt' 8 240) 255` is `15`). Shifts are
multiplication and division by powers of two.

## Type Conversion Builtins

| Function | Signature | Description |
|----------|-----------|-------------|
| `toString` | `a : Str` | Convert to string (extensible — see above). Floats are formatted `%g`-style with the fewest digits (at least 6) that read back as the same value, so `toFloat (toString x)` gives `x` back: `0.1 + 0.2` prints `0.30000000000000004`, `2.0` prints `2`, and a `Float' 32` prints the shortest form for its own precision. Infinities and NaN print as `inf`, `-inf`, `nan`. |
| `toInt` | `a : Maybe` | `Just` an integer: Ints unchanged, finite Floats truncated toward zero, Strings of the form `[+-]?[0-9]+` (no spaces; any size). `Nothing` otherwise. |
| `toFloat` | `a : Maybe` | `Just` a float: numbers converted, Strings parsed as C `strtod` does (but not starting with whitespace). `Nothing` otherwise. |
| `float` | `Num : Float` | Convert a number to a float. |
| `round` | `Float : Int` | Round to the nearest integer, halves away from zero (`round 2.5` is `3`). |
| `floor` | `Float : Int` | Largest integer not greater than the value. |
| `ceil` | `Float : Int` | Smallest integer not less than the value. |

`round`, `floor` and `ceil` return Ints unchanged and give arbitrary-precision
results for large floats; `nan` and infinities are an error.

## Record Introspection Builtins

Functions for inspecting and modifying record structure at runtime:

| Function | Signature | Description |
|----------|-----------|-------------|
| `tag` | `Record : Str` | Constructor `tag` name (e.g., `tag (Just 1)` -> `"Just"`). |
| `typeOf` | `a : Str` | The kind of a value: `"Int"`, `"Float"`, `"Str"`, `"Record"` (including lists, `Just`, ... — see `tag`), `"Function"` or `"Pointer"`. |
| `pointerType` | `a : Str` | The C type a pointer from C points to, as its header names it (`"sqlite3"` for a `sqlite3 *`); `""` for a pointer to `void` or a primitive type, and for anything else. See [C FFI](ffi.md#pointer-types). |
| `fields` | `Record : List` | List of field values; returns `[]` for non-record values. |
| `fieldNames` | `Record : List` | List of field names; returns `[]` for non-record values. |
| `getField` | `Record : Str : Maybe` | Dynamic field access by name; returns `Just value` if present, `Nothing` otherwise. |
| `setField` | `Record : Str : a : Record` | Return copy with field updated; on non-record values returns the original value unchanged. |

## Metaprogramming

| Function | Signature | Description |
|----------|-----------|-------------|
| `values` | `List : List` | Block-to-list collector. When used with `=>`, collects each line of the block as a list element. Used by the FFI annotation DSL. |

## Standard Modules

Functions beyond the prelude live in modules bundled with the compiler.
Import what you need:

```milang
{sort; nub} = import "std/list"
str = import "std/string"
```

| Module | Functions |
|--------|-----------|
| `std/list` | `sort xs`, `sortBy cmp xs` (stable merge sort: equal elements keep their order; `cmp` returns negative / 0 / positive), `nub xs`, `nubBy eq xs`, `groupBy eq xs`, `partition pred xs` (`(yes = …; no = …)`), `flatMap f xs` (also on `Maybe`), `foldRight f z xs`, `scanLeft f acc xs`, `unfold f seed` (`f` returns `Nothing` or `Just {fst = elem; snd = nextSeed}`), `iterate f x` (lazy, infinite) |
| `std/string` | `startsWith s prefix`, `endsWith s suffix`, `words s`, `lines s`, `unwords xs`, `unlines xs`; UTF-8: `codepoints s` (list of Ints), `fromCodepoint n`, `fromCodepoints ns`, `charCount s` (characters, not bytes), `chars s` (one string per character) |
| `std/math` | `sqrt`, `cbrt`, `exp`, `expm1`, `log` (natural), `log10`, `log2`, `log1p`, `pow x y`, `sin`, `cos`, `tan`, `asin`, `acos`, `atan`, `atan2 y x`, `sinh`, `cosh`, `tanh`, `asinh`, `acosh`, `atanh`, `hypot x y`, `fmod x y`, `trunc` (to a Float), `isNaN`, `isInf`, `isFinite`, `degrees`, `radians`, and the constants `pi`, `tau`, `e`, `inf`, `nan`. These are compiler primitives (the C library's libm), not FFI: they fold at compile time and work under `--no-ffi`. |
| `std/result` | `andThen f r`, `map f r`, `mapErr f r`, `withDefault d r`, `orElse f r` (recover from an `Err`), `collect rs` (`Ok` list of values, or the first `Err`), `partition rs` (`(oks = …; errs = …)`), `isOk r`, `isErr r`, `fromMaybe msg m`, `toMaybe r`. Import it whole (`res = import "std/result"`): its `map` would shadow the prelude's |
| `std/builder` | `new`, `from s`, `add b s`, `addAll b strs`, `addLine b s`, `addByte b n`, `addBytes b ns`, `size b` (bytes so far), `toString b`. Builds a string (or binary data) piece by piece in linear time; `acc + piece` in a loop copies the whole string each time. |
| `std/function` | `curry f a b`, `uncurry f pair`, `on f g a b`, `fst pair`, `snd pair` (pairs are `(fst = a; snd = b)` records) |
| `std/monad` | `monad (bind = …; return = …)` builds a do-block processor; `maybe` is the `Maybe` monad |

```milang,run
{maybe} = import "std/monad"

safeDiv a b = if (b == 0) Nothing (Just (a / b))

main world =
  r = maybe =>
    x = safeDiv 100 5
    y = safeDiv x 2
    x + y
  world.io.println r
```

## Memory Management

| Function | Signature | Description |
|----------|-----------|-------------|
| `gc_manage` | `Pointer : Native : Managed` | Wrap an FFI pointer with a finalizer for automatic GC cleanup. See [C FFI — Memory Management](./ffi.md#memory-management-for-ffi-pointers). |

## Operators

| Operator | Signature | Description |
|----------|-----------|-------------|
| `\|>` | `a : (a : b) : b` | Pipe forward: `x \|> f` = `f x`. |
| `>>` | `(a : b) : (b : c) : a : c` | Forward composition. |
| `<<` | `(b : c) : (a : b) : a : c` | Backward composition. |
| `<-` | `Record : Record : Record` | Record merge: `base <- overlay`. |
| `=>` | `(a : b) : a : b` | Block argument: `f => body` passes indented block as last argument. |
| `&&` | `a : a : Num` | Short-circuit logical AND (via `truthy`). |
| `\|\|` | `a : a : Num` | Short-circuit logical OR (via `truthy`). |
| `:` | `a : List : List` | Cons (prepend element to list). |
| `+` `-` `*` `/` `%` `**` | `Num : Num : Num` | Arithmetic (`+` also concatenates strings; `**` takes an integer exponent). |
| `==` `/=` `<` `>` `<=` `>=` | `a : a : Num` | Comparison (structural equality for records). |

## Maybe examples

```milang,run
-- Maybe-returning stdlib usage
p1 = toInt "123"
p2 = toInt "abc"
p3 = toFloat "3.14"
r = (a = 1)

show mi = mi -> Just {val} = toString val; Nothing = "Nothing"

main world =
  world.io.println (show p1)
  world.io.println (show p2)
  world.io.println (toString p3)
  world.io.println (show (getField r "a"))
  world.io.println (show (getField r "b"))
```

Use `default` to extract a value with a fallback:

```milang,run
main world =
  world.io.println (toString (default 0 (Just 42)))
  world.io.println (toString (default 0 Nothing))
  world.io.println (toString (default 99 [1, 2, 3]))
  world.io.println (toString (default 99 []))
```
