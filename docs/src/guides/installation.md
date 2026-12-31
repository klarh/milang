# Installation

Milang compiles programs to C and calls a C compiler (`gcc`, or `cc`,
`clang`: `--cc` chooses) to build them. The compiler itself is a single
executable.

## Pre-built Binaries

Each release has binaries for Linux (static, x86-64), macOS (arm64) and
Windows (x86-64), with their SHA-256 sums:
**<https://github.com/klarh/milang/releases/latest>**

Download the one for your platform, make it executable, and put it on your
`PATH` as `milang`. No Haskell toolchain is needed; a C compiler is, to
compile programs (`milang run --interpret` and `milang repl` run them
without one).

## Building from Source

You need:

| Tool | Minimum version | Purpose |
|------|----------------|---------|
| **GHC** | 9.6+ | Haskell compiler (builds the milang compiler itself) |
| **cabal** | 3.10+ | Haskell build tool |
| **gcc** | any recent | C compiler (milang emits C, then calls gcc to produce binaries) |

### Ubuntu / Debian

```bash
sudo apt install ghc cabal-install build-essential
```

### Arch Linux

```bash
sudo pacman -S ghc cabal-install base-devel
```

### macOS (Homebrew)

```bash
brew install ghc cabal-install gcc
```

Clone the repository and build:

```bash
git clone https://github.com/klarh/milang.git
cd milang
make
```

`make` runs `cabal build` inside the `core/` directory.

If you prefer to do it manually:

```bash
cd core
cabal update
cabal build
```

For a statically linked compiler build (Linux) using Podman, you can use the provided Makefile in the core/ directory:

```bash
cd core
make -f Makefile.static
# now ./milang is available
```

## Verifying the Installation

Start the REPL to confirm everything works:

```bash
./milang repl
```

You should see a `λ>` prompt. Try evaluating an expression:

```text
λ> 2 + 3
5
```

Press Ctrl-D to exit.

Run the test suite to make sure the compiler is healthy:

```bash
make test
```

This compiles and runs every `.mi` file in the repository's test suite, natively and in the interpreter, then this book's examples and the formatter, language server and REPL checks. A successful run ends with lines like `454 passed, 0 failed` and `repl: 0 failures`.
