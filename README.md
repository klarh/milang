# Milang

**Milang** is a minimalist functional programming language with zero keywords. It compiles to C via partial evaluation, targeting `gcc` or `clang`.

```milang
Shape = {Circle radius; Rect width height}

area s = s ->
  Circle = 3.14 * s.radius * s.radius
  Rect = s.width * s.height

main world =
  world.io.println (area (Circle 5))
  world.io.println (area (Rect 3 4))
```

## Highlights

- **Low keywords** — `if` is an ordinary prelude function, not special keyword syntax
- **Partial evaluation** — the compiler reduces everything known at compile time to literals; high-level abstractions can carry zero runtime cost
- **Capability-based IO** — side effects flow through an explicit `world` record; pass only the sub-record a function needs to restrict what it can do
- **Compiles to C** — portable, fast binaries; the emitted C embeds the runtime and needs only a standard C toolchain
- **Five annotation domains** for values — `=` (values), `::` (types), `:~` (traits/effects), `:?` (docs), `:!` (parsing rules)

## Documentation

Documentation source is available in the `docs/` subdirectory of the project.

| Format | Link |
|--------|------|
| Multi-page | [https://klarh.github.io/milang/html/](https://klarh.github.io/milang/html/) |
| Single page | [The Milang Programming Language](https://klarh.github.io/milang/pandoc/single/The-Milang-Programming-Language.html) |

## Quick Start

### Pre-built Binaries

Each release has binaries for Linux (static, x86-64), macOS (Apple silicon)
and Windows (x86-64), with their SHA-256 sums, on its page:
**<https://github.com/klarh/milang/releases>**

Builds of every commit are the artifacts of its
[workflow run](https://github.com/klarh/milang/actions/workflows/build.yml)
(kept for 90 days; downloading needs a GitHub account).

### Prerequisites

| Tool | Version | Purpose |
|------|---------|---------|
| GHC | 9.6+ | Builds the compiler |
| cabal | 3.10+ | Haskell build tool |
| gcc | any recent | Compiles emitted C |

**Ubuntu/Debian:** `sudo apt install ghc cabal-install build-essential`
**macOS:** `brew install ghc cabal-install gcc`

### Build

```bash
git clone https://github.com/klarh/milang.git
cd milang
make
```

For a statically linked compiler build (Linux) using Podman, you can use the provided Makefile in the core/ directory:

```bash
cd core
make -f Makefile.static
# now ./milang is available
```

### Run

```bash
./milang run hello.mi        # compile and run a .mi file
./milang repl                # interactive REPL
./milang compile hello.mi    # emit standalone C to hello.c
./milang reduce hello.mi     # show AST after partial evaluation
make test                    # run the full test suite
```

## A Taste of the Language

### Hello World

```milang
main world =
  world.io.println "Hello, Milang!"
```

### Pattern Matching & ADTs

```milang
List = {Nil; Cons head tail}

sum xs = xs ->
  Nil  = 0
  Cons = xs.head + sum xs.tail

result = sum [-1, 2, 3]
```

### Capability-Based IO

```milang
-- greet can only do IO, not access process or filesystem
greet io name = io.println ("Hello, " + name + "!")

main world =
  greet world.io "Alice"
```

### Custom Operators

```milang
-- declare operator precedence, then define it as a normal function
(|>) :! infixl 1
(|>) x f = f x

double x = 2*x

result = 13 |> double
```

### C FFI

```milang
math = import "/usr/include/math.h"

main world =
  world.io.println (toString (math.sqrt 2.0))
```

## Repository Layout

```
core/       The compiler (Haskell, unified partial-evaluator architecture),
            its C runtime, and the std modules
tests/      Test programs (tests/*.mi, with their expected output or errors)
            and the checks `make test` runs
docs/       mdBook source for the documentation site
```

## License

See [LICENSE](LICENSE).
