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

## Logic

| Function | Signature | Description |
|----------|-----------|-------------|
| `not` | `a : Num` | Logical negation via `truthy`. |

## List Functions

The prelude keeps a small core of list functions; `take`, `drop`, `at`,
`zip`, `push` and the rest are in [`std/list`](#standard-modules). These functions work on `List` values. Functions marked with † also work on `Maybe` via [additive type annotations](./types.md#additive-type-annotations-ad-hoc-polymorphism).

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
| `sum` | `List : Num` | Sum of numeric list. |
| `any` † | `(a : Num) : List : Num` | `1` if predicate is `truthy` for any element (or for `Just` value). |
| `all` † | `(a : Num) : List : Num` | `1` if predicate is `truthy` for all elements (or for `Just` value). |
| `range` | `Num : Num : List` | Integer range `[start, end)`. |
| `reverse` | `List : List` | Reverse a list. |
| `join` | `Str : List : Str` | Join string list with separator (in linear time: build long strings as a list of pieces and join them, rather than with repeated `+`). |
| `len` † | `a : Num` | Length of a string, list, or `Maybe` (`1` for `Just`, `0` for `Nothing`). |

## String Builtins

String operations provided by the C runtime. Strings are byte sequences
(UTF-8 encoded): lengths and indices count bytes, and case mapping and
trimming only affect ASCII characters. The compiler folds these calls at
compile time with exactly the same rules. To work with characters rather
than bytes, use the UTF-8 functions in `std/string` (`codepoints`,
`fromCodepoint`, `charCount`, `chars`).

| Function | Signature | Description |
|----------|-----------|-------------|
| `indexOf` | `Str : Str : Num` | Byte offset of the first occurrence of a substring (`-1` if absent, `0` for `""`). |
| `slice` | `Str : Num : Num : Str` | Bytes from a start index up to (not including) an end index; indices are clamped to the string. Also works on lists. |
| `split` | `Str : Str : List` | Split by a delimiter; an empty delimiter splits into single bytes. |
| `trim` | `Str : Str` | Remove leading/trailing spaces, tabs, CRs and LFs. |
| `toUpper` | `Str : Str` | Convert ASCII letters to uppercase. |
| `toLower` | `Str : Str` | Convert ASCII letters to lowercase. |
| `replace` | `Str : Str : Str : Str` | Replace all occurrences: `replace str old new` (an empty `old` changes nothing). |
| `byteAt` | `Str : Num : Maybe` | The byte at an index as an integer (0–255): `Just` when the index is in range, `Nothing` otherwise. |
| `fromByte` | `Num : Str` | A one-byte string; the argument must be 0–255. |

## Packed Numbers

A string holds any bytes, so numbers can be packed into one: for a GPU
buffer, a binary file or a message to another program (`process.write`
sends a string byte for byte). Each number takes a fixed number of bytes,
little-endian, in the format given by name: `f32`, `f64` (floats), `i8`,
`i16`, `i32`, `i64` (signed integers), `u8`, `u16`, `u32` (unsigned).
Packing and unpacking run at memory speed in the runtime, unlike building
text with `toString`.

| Function | Signature | Description |
|----------|-----------|-------------|
| `pack` | `Str : List : Str` | The numbers of a list packed in a format: `pack "f32" [1.5, 2.0]` is 8 bytes. A float format takes any number; an integer format takes Ints that fit in it (an error otherwise). |
| `unpack` | `Str : Str : List` | The numbers packed in a string: `unpack "f32" b` is a list of Floats (Ints for an integer format). The string's length must be a whole number of them. |
| `unpackAt` | `Str : Str : Num : Maybe` | The number at an index (counting numbers, not bytes): `Just` when it is in range, `Nothing` otherwise. |

```milang,run
main world =
  b = pack "f32" [1.5, 2.0, 0.25]
  world.io.println (toString (len b))              -- 12
  world.io.println (toString (unpack "f32" b))     -- [1.5, 2, 0.25]
  world.io.println (toString (unpackAt "f32" b 2)) -- Just (val = 0.25)
  world.io.println (toString (unpack "u8" (pack "u16" [258])))  -- [2, 1]
```

Typed views (a packed array that knows its format and length, structs
laid out for WGSL or C) are left to libraries: milang-bits' `packed`.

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
| `comptime` | `a : a` | `comptime x` is `x`, computed at compile time, or a compile error naming what it needs that is known only when the program runs. Has a budget of its own. See [Compile Time](./compile-time.md). |
| `comptimeWith` | `Record : a : a` | `comptimeWith (effort = n) x`: `comptime x` with `n` times the budget. |
| `runtime` | `a : a` | `runtime x` is `x`, taken as not known at compile time: nothing depending on it is folded, unrolled or run by the compiler. `runtime f` keeps `f`'s calls calls. |
| `values` | `List : List` | Block-to-list collector. When used with `=>`, collects each line of the block as a list element. Used by the FFI annotation DSL. |

## Standard Modules

Functions beyond the prelude live in modules bundled with the compiler.
Import what you need:

```milang
{take; sort; nub} = import "std/list"
str = import "std/string"
```

| Module | Functions |
|--------|-----------|
| `std/list` | `take n xs`, `drop n xs`, `at xs i` (`Maybe`), `last xs` / `init xs` (`Maybe`), `push xs x` (append), `contains xs x` (by `==`), `product xs`, `zip xs ys` (`[a, b]` pairs), `enumerate xs` (`[index, x]` pairs); `sort xs`, `sortBy cmp xs` (stable merge sort: equal elements keep their order; `cmp` returns negative / 0 / positive), `nub xs`, `nubBy eq xs`, `groupBy eq xs`, `partition pred xs` (`(yes = …; no = …)`), `flatMap f xs` (also on `Maybe`), `foldRight f z xs`, `scanLeft f acc xs`, `unfold f seed` (`f` returns `Nothing` or `Just {fst = elem; snd = nextSeed}`), `iterate f x` (lazy, infinite) |
| `std/string` | `startsWith s prefix`, `endsWith s suffix`, `words s`, `lines s`, `unwords xs`, `unlines xs`, `charAt s i` (the byte at `i` as a one-byte string: `Just`, or `Nothing` outside the string); UTF-8: `codepoints s` (list of Ints), `fromCodepoint n`, `fromCodepoints ns`, `charCount s` (characters, not bytes), `chars s` (one string per character) |
| `std/math` | `abs`, `neg`, `min a b`, `max a b`; `sqrt`, `cbrt`, `exp`, `expm1`, `log` (natural), `log10`, `log2`, `log1p`, `pow x y`, `sin`, `cos`, `tan`, `asin`, `acos`, `atan`, `atan2 y x`, `sinh`, `cosh`, `tanh`, `asinh`, `acosh`, `atanh`, `hypot x y`, `fmod x y`, `trunc` (to a Float), `isNaN`, `isInf`, `isFinite`, `degrees`, `radians`, and the constants `pi`, `tau`, `e`, `inf`, `nan`. The floating-point functions are compiler primitives (the C library's libm), not FFI: they fold at compile time and work under `--no-ffi`. |

Everything else (result helpers, string builders, monads, combinators such
as `id` and `flip`) is library code in
[milang-bits](https://github.com/klarh/milang-bits).

## Parallelism

| Function | Signature | Description |
|----------|-----------|-------------|
| `par` | `a : b : (a, b)` | The pair `(a, b)`, with `a` and `b` evaluated at the same time. |

Since milang values never change, two pure computations cannot interfere
with each other: `par a b` gives exactly the result of `(a, b)`, only
sooner. Compiled programs evaluate `a` on a worker thread while the calling
thread evaluates `b`; when every worker is busy, the two are evaluated one
after the other instead, so `par` can be used freely in recursion:

```milang,run
fib n = if (n < 2) n (fib (n - 1) + fib (n - 2))
pfib n = if (n < 20) (fib n) (add (par (pfib (n - 1)) (pfib (n - 2))))
add p = p._0 + p._1
result = pfib 24
```

Both halves must be pure. A half that uses the world's effects (printing,
files, processes, time, randomness) is a compile error where the compiler
can see it, and otherwise stops the program when it runs. (`world.argv` is
a plain value and may be used.)

The number of threads is the number of processors, or the
`MILANG_THREADS` environment variable when it is set (`MILANG_THREADS=1`
evaluates everything on the main thread). The interpreter evaluates the two
halves one after the other, with the same result.

For work that uses effects, such as waiting on several programs or files
at once, see tasks (`world.task`) in [IO & the World](./io.md#tasks).

## Memory Management

| Function | Signature | Description |
|----------|-----------|-------------|
| `gc_manage` | `Pointer : Native : Managed` | Wrap an FFI pointer with a finalizer for automatic GC cleanup. See [C FFI — Memory Management](./ffi.md#memory-management-for-ffi-pointers). |

Compiled programs collect garbage with a copying collector, by
generations. What a collection finds alive is copied once, into the old
part of the heap; later collections copy only what is alive among the
values made since the one before (values do not change once made, so old
ones cannot point to newer ones), and leave the old part where it is. A
full collection, copying both, comes when the old part has grown to four
times what the last full one kept.

The first collection comes once 8 MiB has been allocated, and each later
one once the new values take the larger of 8 MiB and three times what the
last full collection kept. A program that keeps little alive therefore
stays at a few megabytes, and one that builds a large structure as it goes
(parsing a big input) copies each part of it about twice, rather than at
every collection. Each half of a `par` collects on the same rule, on its
own heap.

`MILANG_GC_GROWTH=n` sets the four (at least 2): a larger `n` collects less
often in more memory. At 2, programs that parse large inputs took a third
longer than at 4 in half the memory; at 8, 5–10% less time than at 4 in
twice the memory. `MILANG_GC_GENERATIONS=0` makes every collection a full
one (generations made parsing JSON, CSV and msgpack 15–20% faster).

Two more environment variables help when looking into memory use:

- `MILANG_GC_STATS=1` reports each collection on stderr (whether it is a
  full one, memory before and after, the old part's size, closure
  environments kept, roots).
- `MILANG_GC_STRESS=n` collects after every `n` bytes allocated, in place of
  the rule above. With a small `n` it is slow, and that is its use:
  `make test-stress` runs the test suite this way under AddressSanitizer, so
  that a value the collector failed to keep is reported where it is used.
  With `n` of a few megabytes it bounds memory more tightly than the rule
  above, at the cost of more collections when much data stays alive.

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
