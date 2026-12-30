# Tooling & Build Notes

This page collects practical tips for building Milang programs and the documentation.

## Running examples and the CLI

- Use the local `./milang` binary in the repository root for running and experimenting with `.mi` files; if you installed `milang` on your PATH you can omit `./`.
- Run `milang --help` or `milang <command> --help` for full option listings.
- Useful commands:
  - `milang run file.mi` — compile and run
  - `milang run --keep-c file.mi` — compile and run, keeping the generated C file
  - `milang compile file.mi -o output.c` — emit standalone C
  - `milang compile --target web file.mi -o app.html` — for the web: `.js` (node), `.mjs` (a module) or `.html` (a page); `--threads none|workers|async` (see [The Web](./web.md))
  - `milang run --target web file.mi` — compile for the web and run it with node
  - `milang reduce file.mi` — show partially-evaluated AST (what the codegen sees)
  - `milang reduce --own file.mi` — the same, only the file's own bindings (not the prelude's)
  - `milang reduce --no-reduce file.mi` — show parsed AST before reduction (formerly `dump`)
  - `milang reduce --no-prelude file.mi` — reduce without prelude injection (formerly `raw-reduce`)
  - `milang reduce --json file.mi` — output structured JSON IR for use in external backends
  - `milang doc file.mi -o file.md` — Markdown reference docs from `:?` annotations and `--` comments; comment lines indented past the `--` become code blocks (so an indented continuation of prose does too: see [Generating Reference Docs](../language/docs.md#generating-reference-docs-milang-doc))
  - `milang fmt -w file.mi ...` — format files in place (see below)
  - `milang lsp` — language server for editors (see below)
  - `milang pin file.mi` — add sha256 pins to URL imports
  - `milang add PACKAGE` / `milang update` — keep `deps.mi`'s package imports (see [Imports](../language/imports.md#keeping-dependencies))
  - `milang api file.mi --since last` — what changed in a module's public names since its last release, and the release that calls for (see [Releasing a package](../language/imports.md#releasing-a-package))
  - `milang api --uses file.mi` — what of the compiler a module uses, and the oldest milang release it works with (see [The Compiler, from Code](../language/compiler.md))
  - `milang --no-ffi run file.mi` / `milang --no-remote-ffi run file.mi` — refuse C FFI imports everywhere / in remote modules
  - `milang repl` — interactive REPL

## Formatting

`milang fmt` tidies whitespace and leaves everything else alone: your line
breaks, comments and string literals stay as they are.

```bash
milang fmt file.mi           # print the formatted file
milang fmt -w *.mi           # rewrite the files in place
milang fmt --check *.mi      # list the files that are not formatted (exit 1 if any)
```

- Each block is indented two spaces past the line that opens it. A line
  that continues a statement (after a trailing `\`, or inside brackets
  left open) keeps its offset from the statement's first line, so aligned
  lists stay aligned.
- Runs of spaces become one; a comma is followed by one space; there are
  no spaces just inside `(` `[` and `)` `]`, and none at the ends of lines.
  The gap before a comment at the end of a line is kept, so comments
  aligned in a column stay aligned.
- At most one blank line in a row, and the file ends with a newline.

Before writing anything, `fmt` parses the result and checks that it is the
same program as before; if it is not (a bug in `fmt`), the file is left
alone and an error is printed.

## Editor support

`milang lsp` is a language server: an editor starts it and talks to it over
stdin and stdout. It gives

- **diagnostics**: the errors and warnings `milang run` would report, for
  the text in the editor, checked a moment after you stop typing;
- **formatting**: as `milang fmt`;
- **hover**: a binding's head, its `::`/`:~` annotations and its
  documentation (as `milang doc` shows them), or the standard library
  reference for builtins and prelude functions;
- **go to definition**: for names in the file, in the blocks around the
  cursor, and in imported modules (`m.name`);
- **an outline**: the bindings, nested as the blocks are;
- **compile-time hints**: at the end of a binding's first line, what
  reducing it took, when that is a tenth of a second or more (see
  [Compile Time](../language/compile-time.md)).

Start it from the project's directory (editors usually do). Setting it up:

Neovim (0.11 or later):

```lua
vim.filetype.add({ extension = { mi = "milang" } })
vim.lsp.config("milang", { cmd = { "milang", "lsp" }, filetypes = { "milang" }, root_markers = { ".git" } })
vim.lsp.enable("milang")
```

Helix (`languages.toml`):

```toml
[language-server.milang]
command = "milang"
args = ["lsp"]

[[language]]
name = "milang"
scope = "source.milang"
file-types = ["mi"]
comment-token = "--"
indent = { tab-width = 2, unit = "  " }
language-servers = ["milang"]
```

Emacs (eglot), with a `milang-mode` for `.mi` files:

```elisp
(add-to-list 'eglot-server-programs '(milang-mode . ("milang" "lsp")))
```

## Running tests

`milang test` finds a project's tests and runs them, several at a time:

```bash
milang test                  # everything under the current directory
milang test lib/ tests/      # under these directories (or these files)
milang test --interpret -j 8 --timeout 60 --exclude sdl
```

A test is a file named `test_*.mi`, or any `NAME.mi` with a `NAME.expected`
or `NAME.mi.errors` next to it. It passes when the program exits 0, prints
no line starting with `FAIL`, and prints exactly `NAME.expected` when that
file exists. With `NAME.mi.errors` instead, every line of that file (blank
lines and `#` comments aside) must appear in what the program writes to
stderr. Programs read an empty stdin. Hidden directories, `bugs` and
`dist-newstyle` are skipped.

A common pattern prints one line per check:

```milang
check label ok world = world.io.println ((if ok "PASS: " "FAIL: ") + label)
```

## C toolchain

Milang emits C and requires a working C toolchain (gcc or clang). On Debian/Ubuntu:

```bash
sudo apt-get install build-essential pkg-config
```



## Building the docs (mdBook)

The repo includes an `mdbook`-style source under `docs/src` and a small preprocessor `docs/mdbook-milang.py` that executes code blocks tagged `milang,run` and appends their output. Two ways to build:

- If the project has a `Makefile`, run `make docs` (required if available).
- Or, install mdBook and run:

```bash
mdbook build docs/src -d docs/out
```

Ensure your mdBook configuration registers the `mdbook-milang.py` preprocessor, or run the script manually when verifying examples.

## Common issues & debugging

- `toInt` / `toFloat` return `Nothing` on parse failure — check results with pattern matching on `Just` / `Nothing`.
- `at`, `charAt` and `getField` return `Nothing` when out-of-bounds or missing.
- Division/modulo by zero is handled at the runtime/C level (implementation-defined); avoid relying on undefined behaviour in portable code.
- Use `milang reduce --no-reduce` to inspect how the parser grouped expressions if you hit unexpected parse errors.


## Releasing milang

Versions are major.minor.bugfix, tagged `vX.Y.Z`. The version is `git
describe` of the newest such tag (`core/gen-version.sh` writes it at each
build: `0.1.0`, or `0.1.0-3-g48bde76` after it). For a release:

1. `./milang api --features --since last` says what the version is: the
   features added since the last release (a minor release), removed (a
   major one), or neither (a bugfix release), and the version that makes:
   ```text
   features since 0.1.1:
     added   world.process.spawn
     ...
   release: minor (v0.1.1 -> v0.2.0)
   ```
   For the standard library, `milang api std/list.mi --since vPREVIOUS` (and
   the others) says the same of what code using it relies on; the release
   is the largest of them.
2. `./milang api --features > core/features/X.Y.Z.txt`, and commit it: what the
   release provides, for `milang api --uses` to find the oldest release a
   package works with.
3. `git tag -a vX.Y.Z`, then `make`: `milang --version` says `X.Y.Z`.

## Quick checklist

- `milang reduce --no-reduce` to verify parser grouping
- `milang reduce` to verify partial evaluation
- `milang reduce --json` to inspect the IR for backend development
- `mdbook build` (or `make docs`) to render the site
