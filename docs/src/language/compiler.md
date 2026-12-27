# The Compiler, from Code

A program can ask, at compile time, what the compiler compiling it can
do, and do without what it cannot. The answers fold away: nothing of the
asking is left in the program that runs.

## `milang` and `build`

Two records describe the compiler and the target:

```milang,run
version = milang.version   -- "0.1.0", or "0.1.0-3-g48bde76" between releases
release = milang.release   -- the release that is from: [0, 1, 0]
os = build.os              -- "linux", "darwin", ...
arch = build.arch          -- "x86_64", "aarch64", ...
```

- **`milang.version`**: the version (`git describe` of the compiler's
  source: the release tag, and how far after it a build is).
- **`milang.release`**: the release's numbers, to compare.
- **`milang.commit`**: the compiler's commit.
- **`milang.features`**: what the compiler provides, by name: its builtins
  and the prelude's names (`toFloat`), the `ffi` functions
  (`ffi.accessor`), the world's capabilities (`world.fs.read.link`) and the
  standard library's names (`std/list.take`). The list is derived from the
  compiler itself, so a new builtin or capability is in it without anyone
  adding it.
- **`build.target`**, **`build.os`**, **`build.arch`**: what the program is
  compiled for: `"c"` and the machine's, natively; `"web"`, `"web"` and
  `"wasm32"` with `--target web` (see [The Web](../guides/web.md)), whose
  world has less in it (no files, for one): `compiles` and
  `milang.features` go by the world of the target compiled for.

## `compiles`

`compiles #(expr)` is `True` when `expr` would compile where it is
written, and `False` when it would not, decided at compile time:

- every name in it is bound (here, or a builtin);
- the modules and records it reads have the fields it reads;
- the world capabilities it uses exist;
- its operands' types fit (`2.0 * toFloat n` does not: `toFloat` gives a
  `Maybe`).

Other errors are not caught: they are reported where the code is used.

The usual use is a fallback for something a compiler may not have:

```milang,run
-- world.fs.read.link is in milang 0.1.0; before, there was no way to read one
readLink world path = if (compiles #(world.fs.read.link)) \
  (world.fs.read.link path) \
  (Err (msg = "this milang cannot read links"))

main world = world.io.println (toString (readLink world "/nonexistent"))
```

The branch that is not taken is dropped before the program is checked, so
a name it uses that this compiler does not have is no error.

## Requiring a compiler

A package that cannot do without something says so with
[milang-bits' `compat`](https://github.com/klarh/milang-bits) package, which
is ordinary milang code over `milang` and `compiles`:

```milang
compat = import' "github:klarh/milang-bits/compat@v0.2.0" (sha256 = "...")
_ = compat.require [compat.atLeast "0.2.0", compat.feature "world.fs.read.link"]
```

A requirement that is not met fails the build, at that line:

```text
error: lib.mi:2:1: _: needs milang 0.2.0 or newer (this is milang 0.1.0)
```

`compat.has "world.fs.read.link"` tests for a feature by name, like
`compiles` for a name or capability; `compat.anyOf [...]` and
`compat.before "0.3"` combine and bound requirements. (`compat` needs
`milang` itself, so it works from milang 0.1.0 on.)

## What a package needs

`milang api --uses` works out what of the compiler a module (and the
modules of its package it imports) uses, and the oldest release that has
all of it:

```bash
$ milang api --uses json/json.mi
uses:
  fold
  len
  std/string.startsWith
  world.io.println
uses when there (behind compiles or has):
  world.fs.read.link
needs: milang 0.1.0 or newer
```

A use inside `compiles #(...)`, or in the branch an `if` takes when such a
test (or a `has "..."`) holds, is listed as used when there: the module
works without it. `compat.feature "x"` counts as a use of `x`, and
`compat.atLeast "0.2.0"` raises the version needed to 0.2.0 at least.

What a release has comes from `core/features/<version>.txt` in the
compiler's source, written at each release with `milang api --features`,
so the oldest release is found without anyone writing it down. A behaviour
change (as when `toString` changed how it writes a `Just`) is not a name,
and is not seen: a package that relies on one requires the version with
`compat.atLeast`. Nor is new syntax: a file an older compiler cannot parse
fails to parse there, before any `require` in it runs, so the error is the
parse error, not what is needed.
