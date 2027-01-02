# C FFI

Milang can call C functions directly by importing a `.h` header file. The compiler parses the header, extracts function signatures, and maps C types to milang types. At code generation time the header is `#include`d and calls are emitted inline — no wrapper overhead.

## Type Mapping

| C type | Milang type | C codegen type |
|--------|-------------|----------------|
| `int` | `Int' 32` | `int` |
| `long`, `int64_t` | `Int' 64` | `int64_t` |
| `short`, `int16_t` | `Int' 16` | `int16_t` |
| `int8_t`, `char` | `Int' 8` | `int8_t` |
| `ssize_t`, `ptrdiff_t` | `Int' 64` | `int64_t` |
| `unsigned int`, `uint32_t` | `UInt' 32` | `unsigned int` |
| `unsigned long`, `uint64_t`, `size_t` | `UInt' 64` | `uint64_t` |
| `unsigned short`, `uint16_t` | `UInt' 16` | `uint16_t` |
| `uint8_t`, `unsigned char` | `Byte` | `uint8_t` |
| `double` | `Float` | `double` |
| `float` | `Float' 32` | `float` |
| `char*` | `Str` (a returned `char*` is `Maybe Str`: `Nothing` for NULL; see [Returning Bytes](#returning-bytes)) | `char*` |
| `void*`, opaque pointers | Opaque handle | `void*` |
| `Nothing` (milang value) | NULL pointer | `NULL` |
| `void` return | `Int` (0) | — |
| `typedef struct { ... } Name` | Record | struct |
| `typedef enum { ... } Name` | `Int` constants | `int64_t` |
| `typedef ret (*Name)(params)` | Callback | function pointer |
| `#define NAME value` | `Int` constant | — |

The compiler generates `::` type annotations for all imported C functions using sized types. For example, a C function `int add(int a, int b)` gets annotated as `add :: Int' 32 : Int' 32 : Int' 32`, while `double sin(double x)` gets `sin :: Float : Float`. These annotations are visible with `milang dump`.


## Importing C Headers

Import a system header the same way you import a `.mi` file:

```milang,run
m = import "math.h"

result = m.sin 1.0
root = m.sqrt 144.0
```

A header path is looked up next to the importing file first. If there is no
such file, it is a system header, found on the C compiler's include path.
Write `"<math.h>"` to skip the local lookup and always use the system header
(for example when a local file of the same name exists). In a module imported
by URL, a plain `"name.h"` is fetched relative to that module's URL, so such
modules must write `"<name.h>"` for system headers.

The result is a record whose `fields` are the C functions declared in the header. Use dot notation to call them.

## Selective Import with `import'`

If you only need a few functions, or need to attach compilation options, use the `import'` form:

```milang,run
m = import' "math.h" (())
result = m.cos 0.0
```

## Associating C Source Files

For your own C libraries, tell the compiler which source files to compile alongside the generated code:

```milang
lib = import' "mylib.h" (src = "mylib.c")
answer = lib.add_ints 3 4
```

The `src` field takes a single source file path (relative to the importing `.mi` file).

## C Code as a String

`import'` with a `code` option imports C given as a string, rather than a
header file. The path only names it, in errors. The string is a header as a
file would hold it: includes, types, and functions with their bodies. The
module has the functions it declares itself, not those of the headers it
includes. It finds headers next to the importing file, as a header there
would.

```milang,run
k = 3.5
src = "double scale(double x) { return x * " + toString k + "; }\n"
c = import' "scale" (code = src)
seven = c.scale 2.0
```

Since [imports are computed at compile time](imports.md#computed-imports),
the string can be built by milang code: a library generating C from a milang
function, say, whose result is compiled into the program. The code is kept
in the cache (`~/.cache/milang/code/`) under its hash; the C the compiler
emits includes it from there. The other options (`flags`, `src`, ...) apply
as they do to a header; `--no-ffi` and `--no-remote-ffi` refuse it as they
refuse a header (see [Security Considerations](#security-considerations)).

An implementation can be given as a string too, with `source`: it is
compiled with the program, as a `src` file would be, and `code` declares what
of it the program calls. `source_lang = "c++"` compiles it as C++ (and links
C++'s library): its functions the program calls are `extern "C"`.

```milang,run
impl = "extern \"C\" long twice(long x) { return x * 2; }\n"
c = import' "twice" (code = "long twice(long x);\n"; source = impl; source_lang = "c++")
eight = c.twice 4
```

## Advanced Options

The options record passed to `import'` supports several `fields`:

| Field | Type | Description |
|-------|------|-------------|
| `src` | `Str` | Single C source file to compile |
| `sources` | `List` | Multiple source files: `["a.c", "b.c"]` |
| `flags` | `Str` | Additional compiler flags (e.g. `"-O2 -Wall"`) |
| `page` | `Str` or `List` | `--target web`: scripts for the page's side (see [The Web](../guides/web.md#javascript-in-packages)) |
| `js` | `Str` or `List` | `--target web`: JS libraries for the program's side (`emcc --js-library`) |
| `cc_flags` | `Str` | Flags passed only to gcc, not to the preprocessor (e.g. `"-DIMPL"`) |
| `include` | `Str` | Additional include directory |
| `filter` | `List` | Selective import: only import the named functions (e.g. `["SDL_Init", "SDL_Quit"]`) |
| `pkg` | `Str` | pkg-config package name — auto-discovers flags and includes |
| `standard_import` | `Int` | `1` = always use the system header (same as writing `"<name.h>"`) |
| `code` | `Str` | C source to import instead of a file (see [C Code as a String](#c-code-as-a-string)) |
| `source` | `Str` | An implementation to compile with the program, as a string (see [C Code as a String](#c-code-as-a-string)) |
| `source_lang` | `Str` | `source`'s language: `"c"` (the default) or `"c++"` |
| `annotate` | `Function` | Annotation function for struct/out/opaque declarations (see [FFI Annotations](#ffi-annotations)) |

Example with multiple options:

```milang
lib = import' "mylib.h" ((
  sources = ["mylib.c", "helpers.c"]
  flags = "-O2"
  include = "vendor/include"
))
```

Using pkg-config for a system library:

```milang
json = import' "json-c/json.h" (pkg = "json-c")
```

## Selective Function Imports

When importing large system headers (e.g., `<SDL2/SDL.h>`), the compiler generates bindings for every visible function — often thousands from transitive includes. Use `filter` to import only the functions you need:

```milang
sdl = import' "<SDL2/SDL.h>" ((
  filter = ["SDL_Init", "SDL_CreateWindow", "SDL_DestroyWindow", "SDL_Quit"]
  flags = "-lSDL2"
))

sdl.SDL_Init sdl.SDL_INIT_VIDEO
```

Only the named functions, enums, and constants are imported; everything else is filtered out.

## Compiler-Only Flags (`cc_flags`)

The `cc_flags` option passes flags to gcc during compilation but **not** to the preprocessor used for header parsing. This enables STB-style single-header libraries:

```c
// mylib.h
#ifndef MYLIB_H
#define MYLIB_H
int my_func(int x);     /* milang sees this */

#ifdef MYLIB_IMPL
int my_func(int x) { return x + 1; }  /* hidden from milang's parser */
#endif
#endif
```

```milang
lib = import' "mylib.h" ((
  cc_flags = "-DMYLIB_IMPL"
))
```

Without `cc_flags`, the implementation section stays hidden from milang's parser (correct), but gcc also doesn't see it, requiring a separate `.c` trigger file. With `cc_flags`, gcc gets `-DMYLIB_IMPL` so it compiles the implementation, while milang only sees the declarations.

## How It Works

1. The import resolver reads the `.h` file and extracts function declarations, struct definitions, enum constants, `#define` integer constants, and function pointer typedefs.
2. Each C function becomes an internal `CFunction` AST node with its milang type signature. Integer types preserve their bit width (e.g., `int` → 32-bit, `int64_t` → 64-bit).
3. Struct and enum type names are resolved so they can be used as parameter and return types.
4. Enum constants and `#define` integer constants become `Int` bindings on the module record.
5. If an `annotate` function is provided, it is called with a compiler-provided `ffi` object and the namespace. The function returns descriptors that generate struct constructors, out-parameter wrappers, or opaque type accessors.
6. During C code generation the header is `#include`d and calls are emitted as direct C function calls. Duplicate `#include` directives are automatically deduplicated.
7. Any associated source files are compiled and linked automatically.

## C Calls Are Effects

The compiler treats every C call as an effect, like a call through `world`:
each call written in the program runs exactly once, and statements in a
function body run in the order they are written. Optimisations never drop a
call whose result is unused, run it twice because its value is used twice,
or skip it when only part of a value is needed (`len [c.next 0, c.next 0]`
still makes both calls). Functions that call C are effectful in the same
way, as are the functions calling those.

The arguments of a single call, or the operands of an operator, are
evaluated in no fixed order; write separate statements to order two calls:

```milang
readTwo st =
  first = lib.step st      -- runs first
  second = lib.step st
  [first, second]
```

When a C function has no side effects, annotate the milang function that
wraps it with `:~ [pure]`. The compiler may then compute its result once
for several uses, or not at all when it is unused:

```milang
add :~ [pure]
add a b = lib.add_ints a b
```

## Structs by Value

C structs defined with `typedef struct` or `struct Name` are automatically mapped to milang records. Fields are accessible by name:

```c
// vec.h
typedef struct { double x; double y; } Vec2;
Vec2 vec2_add(Vec2 a, Vec2 b);
double vec2_dot(Vec2 a, Vec2 b);
```

```milang
v = import' "vec.h" (src = "vec.c")

a = (x = 1.0; y = 2.0)
b = (x = 3.0; y = 4.0)
result = v.vec2_add a b    -- (x = 4.0; y = 6.0)
dot = v.vec2_dot a b       -- 11.0
```

Records passed to struct-taking functions are converted to C structs using C99 compound literals. Struct return values are converted to milang records with the same field names.

## Enum Constants

C enum definitions in headers are exposed as `Int` constants on the module record:

```c
// color.h
typedef enum { RED = 0, GREEN = 1, BLUE = 2 } Color;
int color_value(Color c);
```

```milang
c = import' "color.h" (src = "color.c")

c.RED                    -- 0
c.GREEN                  -- 1
c.color_value c.BLUE     -- uses enum constant as argument
```

Both `typedef enum { ... } Name;` and `enum Name { ... };` are supported. Auto-incrementing values work as in C.

## `#define` Constants

Integer `#define` constants in headers are extracted and exposed on the module record:

```c
// limits.h
#define MAX_SIZE 1024
#define FLAG_A 0x01
#define FLAG_B 0x02
```

```milang
lib = import "limits.h"
lib.MAX_SIZE     -- 1024
lib.FLAG_A       -- 1
```

Both decimal and hexadecimal integer constants are supported. Non-integer `#define`s (macros, strings, expressions) are silently skipped.

## FFI Annotations

For C libraries where the compiler needs more information than the header alone provides — struct constructors, out-parameters, or opaque type accessors — use the `annotate` option. The annotation function receives a compiler-provided `ffi` object and the imported namespace:

```milang
lib = import' "point.h" ((
  src = "point.c"
  annotate = ann
))

ann ffi ns = values =>
  ffi.struct "Point" |> ffi.field "x" "int32" |> ffi.field "y" "int32"
```

### Struct Annotations

`ffi.struct` declares a C struct type and its fields. This generates:

1. A **constructor function** (`make_Name`) that creates a milang record from arguments
2. **Automatic type patching** — C functions using opaque pointers (`void*`) to this struct type get rewritten to accept/return milang records with proper struct layout

```milang
ann ffi ns = values =>
  ffi.struct "Point" |> ffi.field "x" "int32" |> ffi.field "y" "int32"
```

After annotation, `lib.make_Point 10 20` creates a `Point` struct value, and functions like `lib.point_sum` that take `Point*` parameters accept records directly.

Available field types: `"int8"`, `"int16"`, `"int32"`, `"int64"`, `"uint8"`, `"uint16"`, `"uint32"`, `"uint64"`, `"float32"`, `"float64"`, `"string"`, `"ptr"`.

### Out-Parameter Annotations

C functions that return values through pointer parameters can be annotated so they return a record of results instead:

```milang
ann ffi ns = values =>
  ffi.out "point_components" |> ffi.param 1 "int32" |> ffi.param 2 "int32"
```

This transforms `point_components(point, &out1, &out2)` into a function that returns `(out1 = ...; out2 = ...)`. Parameter indices are 0-based positions in the C function signature.

For out-parameters that are opaque pointers (e.g., union types or structs you don't want to map field-by-field), use `"ptr:TypeName"` as the ctype:

```milang
ann ffi ns = values =>
  ffi.out "poll_event" |> ffi.param 0 "ptr:SDL_Event"
```

This allocates `sizeof(SDL_Event)` on the heap, passes the pointer directly (not `&`), and returns it as an opaque handle. You can then use `ffi.opaque` with `ffi.accessor` to read fields from the returned pointer.

### Returning Bytes

milang strings are sized byte arrays: they may hold any bytes, including NUL.
A returned `char*` is read only up to its first NUL, so a C function that
returns binary data should report its length through an out-parameter, and
be annotated with `ffi.bytes`, giving that parameter's index:

```c
// returns a buffer of *outlen bytes (malloc'd; the caller frees it)
unsigned char *compress_data(const char *src, int srclen, size_t *outlen);
```

```milang
ann ffi ns = values =>
  ffi.bytes "compress_data" 2 |> ffi.free "free"
```

`lib.compress_data s (len s)` then returns a `Str` of exactly `*outlen`
bytes (`""` when the pointer is NULL). The length parameter is no longer an
argument. `ffi.free "fname"` calls a C function (here `free`) on the pointer
once the bytes are copied; leave it out when the memory belongs to the C
library. Other out-parameters can be added with `ffi.param`, as for
`ffi.out`; the result is then `(value = bytes; out3 = ...)`.

A returned `char*` is normally `Maybe Str` (`Nothing` for NULL). For a
function that never returns NULL, `ffi.nonnull` makes the result a plain
`Str` (and NULL, if it does happen, becomes `""`):

```milang
ann ffi ns = values =>
  ffi.nonnull "lib_version"
```

### Nullable Pointers (Nothing → NULL)

Any C function parameter typed as a pointer (`void*`, `struct*`, etc.) accepts `Nothing` as a milang value, which is passed as `NULL` to C. This is useful for optional parameters:

```milang
-- SDL_RenderCopy(renderer, texture, srcrect, dstrect)
-- Pass Nothing for srcrect and dstrect to use the full texture
lib.SDL_RenderCopy renderer texture Nothing Nothing
```

Non-`Nothing` values are passed as normal pointers. This works for all pointer parameters automatically — no annotation is needed.

### Pointer Types

A pointer returned by a C function remembers the type its header gives it:
`Db *db_open(...)` returns a pointer to `Db` (`const`, `struct` and the like
do not count, so `const struct Db *` is the same type). A parameter declared
as a pointer to a named type only accepts a pointer to that type, or one
whose type is not known; anything else stops the program with an error
naming the function and both types, instead of handing C the wrong memory:

```
db_close: expected a pointer to Db, got a pointer to Stmt
```

Pointers to `void` and to primitive types (`long *`, `uint8_t *`, ...) carry
no type and are not checked: such pointers are usually buffers that C code
converts freely. `gc_manage` keeps the type of the pointer it wraps, and
`pointerType p` gives it (`""` when there is none).

To have your own handles checked, declare them as named, incomplete types
rather than `void *`:

```c
typedef struct Db Db;          /* defined only in the .c file */
Db *db_open(const char *path);
void db_close(Db *db);
```

### Opaque Type Annotations

For opaque struct types (where you can't or don't want to map the full struct layout), use `ffi.opaque` with `ffi.accessor` to generate field accessor functions:

```milang
ann ffi ns = values =>
  ffi.opaque "Event"
    |> ffi.accessor "type" "int32"
    |> ffi.accessor "detail.code" "int32"
```

This generates accessor functions on the module: `lib.Event_type event` and `lib.Event_detail_code event`. Dot-separated paths (like `detail.code`) access nested struct fields. The accessor functions are compiled to inline C that casts the opaque pointer and reads the field directly.

When the opaque type is defined in a separate header from the API header being imported, use `ffi.include` to specify the type definition header:

```milang
ann ffi ns = values =>
  ffi.opaque "SDL_Event"
    |> ffi.include "<SDL2/SDL_events.h>"
    |> ffi.accessor "type" "uint32"
```

System includes (angle brackets) and quoted includes are both supported. The include is added to the generated C code so the type is visible for the accessor cast.

### Combining Annotations

Multiple annotations can be declared in a single `values =>` block:

```milang
ann ffi ns = values =>
  ffi.struct "Point" |> ffi.field "x" "int32" |> ffi.field "y" "int32"
  ffi.out "decompose" |> ffi.param 1 "int32" |> ffi.param 2 "int32"
  ffi.opaque "Handle" |> ffi.accessor "id" "int64"
```

## Callbacks (Function Pointers)

Milang functions can be passed to C functions that expect function pointers. Define the callback type with `typedef`:

```c
// callback.h
typedef long (*IntFn)(long);
long apply_fn(IntFn f, long x);
long apply_twice(IntFn f, long x);
```

```milang
cb = import' "callback.h" (src = "callback.c")

cb.apply_fn (\x -> x * 2) 21        -- 42
cb.apply_twice (\x -> x + 1) 0      -- 2

-- Named functions work too
square x = x * x
cb.apply_fn square 7                 -- 49
```

The compiler generates a trampoline that converts between C calling conventions and milang's closure-based evaluation. Multi-parameter callbacks are supported:

```c
typedef long (*BinFn)(long, long);
long fold_range(BinFn f, long init, long n);
```

```milang
add_fn acc i = acc + i
cb.fold_range add_fn 0 10    -- sum of 0..9 = 45
```

Callbacks are pinned as GC roots, so they remain valid even if the C library stores and calls them later (e.g., event handlers in GUI frameworks).

## Security Considerations

C code bypasses milang's capability model — a C function can perform arbitrary IO, allocate memory, or call system APIs regardless of what capabilities were passed to the milang caller. Use the following flags to restrict FFI access:

- **`--no-ffi`** — disallow all C header imports. Any `import "*.h"` will fail.
- **`--no-remote-ffi`** — allow local `.mi` files to use C FFI, but prevent URL-imported modules from importing C headers. This stops remote code from escaping the capability sandbox through native calls.

Both apply to C given as a string (`code`) as they do to a header: it is in the
remote zone when the `import'` is written in a remote module. A local file
passing a remote library's output as `code`, a generator's, vouches for that
code as it would for a code generator it ran: the import is the local file's.
`milang reduce` shows the code.

These flags are especially important when running untrusted or third-party milang code.

## Memory Management for FFI Pointers

By default, pointers returned from C functions are **unmanaged** — they become `MI_POINTER` values that are never freed. For short-lived programs this is fine, but long-running programs will leak memory.

### Automatic cleanup with `gc_manage`

Use the `gc_manage` builtin to associate a pointer with a finalizer function. The garbage collector will automatically call the finalizer when the value becomes unreachable:

```milang
ffi = import' "mylib.h" (src = "mylib.c")

-- Wrap the pointer with its free function
obj = gc_manage (ffi.myobj_create 42) ffi.myobj_free

-- Use normally — FFI functions accept managed pointers transparently
val = ffi.myobj_read obj

-- No manual free needed! The GC handles cleanup.
```

`gc_manage` takes two arguments:
1. A pointer value (from an FFI allocation function)
2. A native function (the FFI free/destructor function)

It returns an `MI_MANAGED` value that behaves identically to a regular pointer in FFI calls — all existing FFI functions work without modification.

### When to use `gc_manage`

- **Use it** for objects that your code allocates and should own: arrays, buffers, file handles, database connections.
- **Don't use it** for pointers returned by C functions that manage their own lifetime (e.g., `stdin`, shared library handles).

### C-level registration

FFI implementors who prefer to register finalizers in C can use `mi_managed()` directly:

```c
// In your FFI .c file — declare the runtime function
extern MiVal mi_managed(void *ptr, void (*finalizer)(void*));

MyObj* myobj_create(long val) {
    MyObj *obj = malloc(sizeof(MyObj));
    obj->value = val;
    // Register with GC — milang code gets an MI_MANAGED value automatically
    return obj;  // still returns raw pointer; use gc_manage from milang instead
}
```

> **Note:** When using C-level `mi_managed()`, the FFI wrapper function should return `MiVal` directly rather than a raw pointer. In most cases, using `gc_manage` from milang code is simpler.

### How the GC works

Compiled programs allocate values in an arena. When it has grown past a
threshold (8 MiB, then the larger of 8 MiB and twice the data that
survived the last collection; see [Memory Management](./stdlib.md#memory-management)),
the next iteration of a tail-recursive loop runs a copying collection:
everything reachable from the program's live variables is copied to a fresh
arena and the old one is freed. Memory in long-running loops therefore stays
bounded.

Managed pointers are traced too:

- A managed pointer's finalizer runs **exactly once**: after a collection
  finds the value unreachable, or when the program exits normally (`main`
  returns, or `process.exit`), whichever comes first. A program that stops
  with a runtime error does not run finalizers.
- A value that is still reachable is never finalized. Holding the raw
  pointer in C memory does not count: keep the managed value itself alive
  for as long as C may use the pointer.
- The finalizer can be a C function or any milang function; it is given
  the pointer, and is not called for a null pointer.

Under `milang run --interpret`, finalizers run when the program exits.
