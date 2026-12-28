# Traits & Effects (`:~`)

The `:~` annotation domain attaches trait or effect information to a binding. It describes *what capabilities* a function uses — console IO, file reads, process execution, and so on. Traits annotations are orthogonal to type annotations (`::`) and can coexist on the same binding.

## Syntax

```milang
name :~ traitsExpr
```

The traits expression is typically a list of effect names:

```milang
greet :~ [console]
greet world = world.io.println "hello"
```

## Effect Names

| Effect | Capabilities covered |
|--------|---------------------|
| `console` | `io.println`, `io.print`, `io.eprintln`, `io.eprint`, `io.readLine`, `io.readAll` |
| `fs.read` | `fs.read.file`, `fs.read.exists`, `fs.read.list`, `fs.read.stat` |
| `fs.write` | `fs.write.file`, `fs.write.append`, `fs.write.remove`, `fs.write.mkdir` |
| `process` | `process.exec`, `process.run`, `process.exit` |
| `env` | `getEnv` |
| `time` | `time.now`, `time.monotonic`, `time.sleep` |
| `random` | `random.bytes`, `random.seed` |
| `task` | `task.spawn`, `task.await`, `task.try`, `task.channel`, `task.send`, `task.recv`, `task.recv'`, `task.close`, `task.cancel` |

Use `[]` (empty list) or define a name bound to `[]` to declare a function as pure:

```milang
pure :~ []

add :~ pure
add a b = a + b
```

## Defining Effect Groups

You can define reusable groups of effects:

```milang
readonly :~ [console, fs.read]
readwrite :~ [console, fs.read, fs.write]
```

Then reference those groups in other annotations.

## Example

```milang,run
distance :~ []
distance x1 y1 x2 y2 = (x2 - x1)**2 + (y2 - y1)**2

main world =
  world.io.println (distance 0 0 3 4)
```

## Combining with Other Domains

All annotation domains can coexist on a single binding:

```milang
add :? "Add two numbers"
add :: Num : Num : Num
add :~ []
add a b = a + b
```

## Current Status

Trait annotations are parsed, stored, and **enforced** by the compiler: it
infers the effects of every binding from its uses of `world`, and a function
whose inferred effects are not a subset of its declared traits is a compile
error.

**A function without a `:~` annotation has its effects inferred**, as its
type is: it is not checked, and its callers take on what it does. An
annotation is a promise the compiler holds the function to. `main` holds
every capability (unless it is annotated too, which limits the whole
program).

```milang
-- Inferred: uses the console, and its callers do too
helper world = world.io.println "ok"

-- Declared pure, but uses the console: a compile error
quiet :~ []
quiet world = world.io.println "oops"
```

The check follows `world` by its name, as a function's parameter or bound
to part of it; a capability passed under another name (`greet io =
io.println "hi"`) is not yet followed into the function.
