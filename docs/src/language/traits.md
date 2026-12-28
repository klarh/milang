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

## How It Is Checked

Trait annotations are **enforced** by the compiler. A capability is a value:
`world`, or a part of it such as `world.fs.write`, passed as an argument
like any other. The compiler follows capabilities from `main` wherever they
go, whatever they are called: into a function's parameters, local names,
records, lists and closures. Calling one (`world.io.println`, or
`fsw.remove` where `fsw` was given `world.fs.write`) is its effect.

**A function without a `:~` annotation has its effects inferred**, as its
type is: it is not checked, and its callers take on what it does. An
annotation is a promise the compiler holds the function to: if it does more,
with what it is given or what it calls, it is a compile error. `main` holds
every capability (unless it is annotated too, which limits the whole
program).

```milang,run
-- Inferred: uses the console, and its callers do too
helper world = world.io.println "ok"

-- Given only the console, so it can only use the console
say :~ [console]
say io s = io.println s

main world =
  helper world
  say world.io "hi"
```

Each of these is refused, though none of them names `world`'s effect where
it is declared:

```milang,error
quiet :~ []
quiet world = world.io.println "oops"
-- error: quiet declared :~ [] but uses [console]

-- world under another name
tidy :~ [fs.read]
tidy w path = w.fs.write.remove path
-- error: tidy declared :~ [fs.read] but uses [fs.write]

-- only part of world, but the part that writes
killer :~ [fs.read]
killer fsw path = fsw.remove path
-- error: killer declared :~ [fs.read] but uses [fs.write]

main world =
  tidy world "/nowhere/x"
  killer world.fs.write "/nowhere/y"
```

What a function does depends on what it is given, so it is checked at each
call with what that call gives it, and where it is defined with `world` for a
parameter named `world`. Where a capability goes somewhere the compiler
cannot follow (a C function, or a builtin such as `task.spawn` given a
function), it counts as everything it could do: the check may refuse a
program that would not have used a capability, never accept one that does.
