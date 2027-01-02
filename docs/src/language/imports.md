# Imports & Modules

Every `.mi` file is a module. Importing a module evaluates it and returns a record containing its top-level bindings (all but the [private](#visibility) `_`-prefixed ones). You bind that record to a name and access its members with dot notation — no special export lists or visibility modifiers.

## Local Imports

Use `import` with a file path (relative to the importing file's directory):

```milang
math = import "lib/mymath.mi"

area = math.circle_area 5
```

The result of `import` is a record, so `math.circle_area` and `math.pi` access individual bindings from the imported file.

## A Complete Example

```milang,run
-- Suppose lib/mymath.mi contains:
--   pi = 3.14159
--   circle_area r = pi * r * r

-- We can inline the same definitions here to demonstrate:
pi = 3.14159
circle_area r = pi * r * r

circumference r = 2 * pi * r
```

## Standard Modules

The prelude stays small; more utilities ship with the compiler as modules
named `std/...` (`std/list`, `std/string`, `std/math`).
They are imported like files, and are usually destructured:

```milang,run
{sort; nub} = import "std/list"

result = sort (nub [3, 1, 3, 2])
```

See the [Standard Library Reference](./stdlib.md#standard-modules) for their contents.

Operators are destructured in parentheses, as in
`{(<+>); add = (<+>)} = import "ops.mi"`, and keep the module's precedence;
see [Importing operators](./user-operators.md#importing-operators).

## URL Imports

Remote modules are imported the same way — just use a URL:

```milang
collections = import "https://example.com/milang-stdlib/collections.mi"

total = collections.sum [1, 2, 3]
```

The compiler downloads the file and caches it locally. On subsequent runs the cached version is used.

A URL import has to be pinned (below) before the program will compile; an unpinned one is an error. Run `milang pin` on the file to add the pins.

Inside a remote module, a relative path is resolved against the module's own URL, and a path starting with `/` against the root of its site. `std/` modules and the prelude come from the compiler, as they do for local files.

## Pinned Imports with `import'`

URL imports must be pinned by their SHA-256 hash using the `import'` form:

```milang
lib = import' "https://example.com/lib.mi" (sha256 = "a1b2c3...")
```

If the downloaded content does not match the hash, compilation fails. The hash also covers every module the import pulls in, so the imports inside a remote module need no pins of their own. The `milang pin` command computes the hashes and writes them into your file, both for plain `import` lines and for `import'` lines whose options have no `sha256` yet:

```bash
$ milang pin main.mi
Pinned: https://example.com/lib.mi sha256="a1b2c3d4e5f6..."
```

A remote module cannot pass build options (`flags`, `cc_flags`, `src`, `include`) to the C compiler: only local files can.

## Packages from Git Repositories

A package import names a git repository, a path inside it and a tag:

```milang
json = import' "git+https://example.com/bits.git//json@v1.2" (sha256 = "...")
md   = import' "github:owner/bits/markdown@1.2" (sha256 = "...")
```

- **`git+URL`** is any URL git can clone (`https://`, `ssh://`, `file://`); `//` separates the repository from the path inside it. `github:owner/repo/path` is short for `git+https://github.com/owner/repo//path`.
- **The tag** after `@` can be the whole tag or its end: `@1.2` finds `v1.2` or `json-1.2` (but not `11.2` or `0.1.2`). If several tags end that way, the import is an error that lists them. With no `@`, the repository's default branch is used.
- **The package's module** is, for a path ending in `n`, the first of `n.mi`, `src/n.mi` and `main.mi` in that directory. With no path, the whole repository is the package, and `n` is the repository's name.

The repository is fetched whole at that tag, once for every package taken from it, and the pin is a hash of its files. Within it, modules import each other by relative path as local files do, so packages from one repository always come from the same version. An import cannot leave the repository.

Like URL imports, package imports must be pinned; `milang pin` writes the pins. A pinned package is kept in the cache (`~/.cache/milang/pkg` on Linux) and is used from there without contacting the repository. Changing an import's tag without updating its pin fetches the repository again, and then fails the pin.

A package's own package imports carry their own pins: the pin of a repository covers only its own files.

Unlike a module imported by URL, a package may compile its own C sources (`src`, `flags`, ... in its imports): it is pinned code, but it is code that runs on your machine when you build. `--no-remote-ffi` refuses C imports in packages as it does in remote modules.

### A project's dependencies

A good place for package imports is one ordinary module, `deps.mi`, that the rest of the project imports:

```milang
-- deps.mi
json = import' "github:owner/bits/json@v1.2" (sha256 = "...")
md   = import' "github:owner/bits/markdown@v1.2" (sha256 = "...")
```

```milang
deps = import "deps.mi"
main world = world.io.println (deps.md.toHtml "# Hello")
```

### Keeping dependencies

Two commands keep that file:

```bash
$ milang add github:owner/bits/json          # newest release, pinned
Added json = github:owner/bits/json@json-1.3
$ milang add github:owner/bits/markdown@v1.2 --as md
$ milang update --dry-run                    # what would change
json: up to date (json-1.3); json-2.0 is out (a new major version: milang update --major json)
md: v1.2 -> v1.10
$ milang update                              # or: milang update md
json: up to date (json-1.3); json-2.0 is out (a new major version: milang update --major json)
md: v1.2 -> v1.10
(compiled main.mi with the new versions)
```

- **`milang add PACKAGE`** fetches the package, checks it has a module, and appends a pinned import to `deps.mi` (created if needed; `--file` names another). The name is the package's own (`--as` chooses another). Without a tag, it takes the newest release: tags that are a version, after the package's name and `-` (`json-1.3`) or, if the repository has none of those, after nothing or `v` (`v1.3`). With no release tags at all, it uses the default branch.
- **`milang update [NAME...]`** moves each import (or the ones named) to the newest tag of its series with the same major version: the tags with the same text before the version (`v1.2` → `v1.10`, `json-1.2` → `json-1.3`; versions compare by number, and `v1.3-rc1` is not newer than `v1.2`). A new major version (`v2.0` for `v1.2`, and `v1.0` for `v0.4`) is only reported; `--major` takes it. It writes the new tag the way the old one was written (`@1.2` → `@1.10`) and the new pin. An import of a default branch is pinned to that branch's newest commit. `--dry-run` only shows what would change.
- **Then `milang update` compiles the project against the new versions**: `main.mi` next to `deps.mi`, or the programs named with `--check FILE` (as many as you like). An update a program does not compile with (a name the package no longer has, a type that no longer fits) is undone, with the errors, and the others are kept; the command fails. `--no-check` skips this. Compiling is not testing: run the project's tests too.

A version number is the package author's promise; compiling your own code against the new version checks the part of it you rely on.

### Releasing a package

`milang api` lists a module's public names (the ones not starting with `_`, including the modules of the same package it imports, and the C names an `import'` picks with `filter`), with each function's parameters, each union's constructors and fields, each record's fields and each `::` annotation:

```bash
$ milang api json/json.mi
parse text
render value  :: Json : Str
Json = {JNull; JBool b; JNum n; JStr s; JArr items; JObj fields}
```

Given two versions, it says what changed and the release that calls for:

```bash
$ milang api json/json.mi --since last         # the newest release tag of json
json/json.mi at json-1.3 -> json/json.mi now
major render: takes 2 arguments (was 1): value -> opts value
minor renderPretty: added
release: major (json-1.3 -> json-2.0)
$ milang api github:owner/bits/json@1.2 @1.3   # two releases of a package
```

- **major**: a name removed; a function taking more or fewer arguments; a changed `::` annotation; a union constructor removed, added (code matching on every constructor must handle it) or given other fields; a name becoming another kind of thing.
- **minor**: names (or record fields) added; an annotation added or removed.
- **patch**: no change to the public names.

`--since` takes a tag (or its end, as imports do), `last` for the newest release tag, or any commit (`HEAD`). The comparison is of the source alone, so it cannot see a change in what a function does, or in a type the checker cannot tell from the code; a patch release still needs its tests, and an unannotated function's type changes are only seen through its parameters.

## C Header Imports

When the path ends in `.h`, the compiler parses the C header and exposes its functions as milang bindings. See the [C FFI](./ffi.md) chapter for details.

```milang,run
m = import "math.h"
result = m.sin 1.0
```

You can also associate C source files and compiler flags with `import'`:

```milang
lib = import' "mylib.h" (src = "mylib.c")
answer = lib.add_ints 3 4
```

## Computed Imports

`import` and `import'` are functions run when the program is compiled. Their
path and options can be any expression known at compile time, not only a
literal:

```milang,run
dir = "std"
pick name = import (dir + "/" + name)
m = pick "math"
roots = map (\x -> m.sqrt x) [4.0, 9.0]
```

An import written with a literal path is resolved before the program is
reduced, as it always was; one with a computed path or option is resolved
as the program is reduced, once what it needs is known. A function may
import what its parameter names (`load name = import name`): each call
whose argument is known at compile time imports that module.

Three things need an import written literally:

- **A path known only when the program runs** (read from input, an
  argument of `main`) is a compile error: imports happen when the program
  is compiled.
- **Operators** picked out of a module (`{(<+>)} = import path`) get their
  precedence from it when the file is parsed, before anything is computed;
  from a computed import they are an error.
- **A module imported by URL, or a package,** may only import paths and
  options it writes as literals. What it fetches then stays what its source,
  and its pin, say, and nothing computed at compile time leaves the machine
  in a URL. A local file computing a URL import gives it a `sha256` option:
  `milang pin` pins only literal URLs.

A computed import can't close an import cycle (a module importing, in turn,
the module computing the import): the cycle needs a literal path.

## Circular Imports

Milang supports circular imports. When module A imports module B and B imports A, the resolver detects the cycle and marks the circular bindings as lazy (thunks) to break the dependency. Both modules load correctly and can reference each other's bindings.

## Diamond Imports

If two modules both import the same third module, it is loaded and evaluated only once. The two importers share the same record, so there is no duplication or inconsistency.

## Visibility

A module exports its top-level bindings, except those whose names start
with an underscore and a letter (`_helper`), which are private to it. The
module's own functions use them freely, but reading one from outside, as
`m._helper` or through `{_helper} = import "m.mi"`, is a compile error:

```milang
-- lib.mi
_scale = 10
scaled x = x * _scale     -- exported; uses the private _scale

-- main.mi
lib = import "lib.mi"
a = lib.scaled 4          -- 40
b = lib._scale            -- error: lib._scale is private to its module
```
