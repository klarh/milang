# IO & the World

Milang uses a capability-based IO model. Side effects are not global — they flow through an explicit `world` record that the runtime passes to `main`. If a function never receives `world` (or a sub-record of it), it cannot perform IO.

## Hello World

```milang,run
main world =
  world.io.println "Hello, world!"
```

`main` is the program entry point. It receives `world` and its return value becomes the process exit code.

## The World Record

`world` is a record containing sub-records for different capabilities:

| Path | Description |
|------|-------------|
| `world.io` | Console IO (println, print, eprintln, eprint, readLine, readAll) |
| `world.fs.read` | Read-only filesystem (file, exists, list, stat, lstat, link) |
| `world.fs.write` | Write filesystem (file, append, remove, mkdir) |
| `world.fs` | Full filesystem access (read + write) |
| `world.process` | Process execution and exit |
| `world.time` | Wall clock, monotonic clock, sleep |
| `world.random` | Random bytes and seeds from the OS entropy source |
| `world.task` | Tasks running at the same time, and channels between them |
| `world.argv` | Command-line arguments (pure — no effect) |
| `world.getEnv` | Read environment variables |
| `world.page` | The page (`--target web` only: see [The Web](../guides/web.md)) |
| `world.fetch` | HTTP requests (`--target web` only) |

A program compiled for the web (`--target web`) has less: no files, other
programs, standard input or environment; it has the page and `fetch` (see
[The Web](../guides/web.md)).

## Console IO

```milang
world.io.println msg          -- print to stdout with trailing newline
world.io.print msg            -- print to stdout without newline
world.io.eprintln msg         -- print to stderr with trailing newline
world.io.eprint msg           -- print to stderr without newline
line = world.io.readLine "> " -- show a prompt ("" for none), read one line
input = world.io.readAll 0     -- the rest of stdin as one String
```

Operations with no natural input, like `readAll`, take a placeholder
argument (write `0`). That makes each use a separate call: two
`world.io.readAll 0` or `world.time.now 0` expressions run twice, in order.

Values print exactly as `toString` formats them, except that strings are
printed without quotes.

`readLine` returns `Just` the line (without its trailing newline) or
`Nothing` at end of input, so a program can tell an empty line from the end
of the input:

```milang
echoAll io = (io.readLine "") -> Nothing = 0; Just line = io.println line + echoAll io
```

## File IO

File operations are split by capability: `world.fs.read` for reading and
`world.fs.write` for writing. This enables fine-grained trait annotations.

Operations that can fail return a `Result` (declared in the prelude as
`Result = {Ok value; Err msg}`):

```milang
content = world.fs.read.file "data.txt"      -- Ok contents / Err msg
world.fs.write.file "out.txt" "text"         -- Ok 0 / Err msg
world.fs.write.append "log.txt" "new line\n" -- Ok 0 / Err msg
exists = world.fs.read.exists "data.txt"     -- 1 or 0
world.fs.write.remove "tmp.txt"              -- Ok 0 / Err msg (a file or an empty directory)
world.fs.write.mkdir "out/logs"              -- Ok 0 / Err msg (creates parents; Ok if it exists)
names = world.fs.read.list "src"             -- Ok [names] / Err msg (sorted, no . or ..)
info = world.fs.read.stat "data.txt"         -- Ok {size; isFile; isDir; mtime; isLink; ...} / Err msg
info = world.fs.read.lstat "current"         -- the same, of a symbolic link itself
target = world.fs.read.link "current"        -- Ok target / Err msg (not a symbolic link)
```

An `Err`'s message says what failed, on which path, and why, in the
system's words: `Cannot list directory: logs: Permission denied`.
Reading a directory as a file is an `Err` (`...: Is a directory`).

`stat` gives:

| Field | Meaning |
|---|---|
| `size` | Length in bytes |
| `isFile`, `isDir` | `1` or `0` |
| `mtime` | Modification time, in seconds since the Unix epoch (a Float) |
| `isLink` | `1` if the path itself is a symbolic link |
| `inode`, `dev` | The file's number and its filesystem's: together they name a file, so hard links to one file have the same pair |
| `nlink` | How many hard links the file has |
| `blocks` | Space on disk, in 512-byte blocks (a sparse file may take less than its size) |
| `mode` | Permission bits: `rw-r--r--` (octal 644) is `420` |
| `uid`, `gid` | Owner and group (`0` on Windows) |

`stat` follows a symbolic link: it describes what the link points to (and
is an `Err` for a link to nothing), with `isLink` saying the path was a
link. `lstat` describes the link itself, without following it (`isFile`
and `isDir` are `0` for a link). `link` gives a link's target as written in
it. On Windows, `inode` is the file index, `dev` the volume's serial
number, and `mode` comes from the read-only attribute.

`list`, `stat`, `lstat`, `link` and `mkdir` take a path of any length on
Linux and macOS: one longer than the system takes in one call (4,096 bytes
on Linux) is followed a folder at a time, the way `find` and `du` do.
`file`, `exists` and the other writes take what the system takes.

```milang
showFile io fs path = (fs.file path) -> Ok {value} = io.println value; Err {msg} = io.eprintln msg
```

## Process

```milang
output = world.process.exec "ls" ["-la", "my dir"]  -- Ok stdout / Err msg
result = world.process.run (cmd = "git"; args = ["status"])
world.process.exit 1                                -- exit immediately with a status code
```

`exec` runs the command through the shell, passing each argument
literally (quoted, so spaces, `$` and `;` in arguments are not
interpreted). It returns `Ok` with the command's standard output, or
`Err` if the command exits with a non-zero status.

`run` gives full control. It takes one record, in which only `cmd` is
required:

| Field | Meaning |
|-------|---------|
| `cmd` | The program, looked up on `PATH` (no shell is involved) |
| `args` | List of arguments, passed exactly as given |
| `stdin` | String written to the program's standard input |
| `cwd` | Working directory to run it in |
| `env` | List of `"NAME=value"` strings added to the environment |

It returns `Ok (status; stdout; stderr)` once the program has run,
whatever its exit status (a program killed by signal *n* has status
128 + *n*), or `Err msg` when it could not be started at all:

```milang
countLines world text =
  (world.process.run (cmd = "wc"; args = ["-l"]; stdin = text)) ->
    Ok {value = {status = 0; stdout}} = Ok stdout
    Ok {value = {status; stderr}} = Err ("wc failed (" + toString status + "): " + stderr)
    Err {msg} = Err msg
```

### Programs that keep running

`spawn` starts a program and returns straight away, with a pipe to its
standard input and one from its standard output (its standard error is
the program's own). It takes the record `run` takes, without `stdin`, and
gives `Ok` with a `Process`, or `Err msg`:

```milang
main world =
  pr = world.process
  (pr.spawn (cmd = "bc"; args = ["-q"])) ->
    Ok {value} =
      _ = pr.write value "2 ^ 64\n"
      world.io.println (pr.readLine value)   -- Just "18446744073709551616"
      pr.wait value                          -- 0: its input closed, it exits
    Err {msg} = world.io.eprintln msg
```

| Function | Gives |
|----------|-------|
| `write p text` | `Ok 0`, or `Err msg` when it no longer reads its input |
| `readLine p` | `Just line` (without the newline, or a `\r\n`), `Nothing` at the end of its output |
| `read p n` | `Just` what it has written, up to `n` bytes, once there is some; `Nothing` at the end |
| `closeInput p` | `0`: it sees the end of its input |
| `wait p` | its exit status, once it exits (its input is closed first; what it writes meanwhile is kept for reading) |
| `kill p` | `0`: it is asked to stop (`SIGTERM`; on Windows it is terminated) |

`readLine`, `read` and `wait` also take `(process = p; timeout = seconds)`
in place of `p`, and then give `Timeout` when the time passes first:

```milang
nextEvent world p = (world.process.readLine (process = p; timeout = 0.05)) ->
  Just {val} = Event val
  Nothing = Closed
  Timeout = Idle
```

Tasks can share a `Process`: one can wait in `readLine` while another
writes. A program still running when yours exits is stopped then: its
input is closed and it is asked to stop, and killed if it has not after a
second.

#### Memory shared with a program

For a lot of data at a time (a frame's geometry, a simulation's state),
`spawn` takes `shared = n`: *n* bytes of memory, zeroed, shared with the
program. Your program writes and reads them at byte offsets, and the pipe
says when to look:

```milang
send world p xs =
  pr = world.process
  bytes = pack "f32" xs
  _ = pr.put p 0 bytes                                  -- Ok 0
  _ = pr.write p ("frame " + toString (len bytes) + "\n")  -- the doorbell
  pr.readLine p                                         -- Just "done": it has read them
```

| Function | Gives |
|----------|-------|
| `put p offset bytes` | `Ok 0` once the bytes are written at `offset` |
| `get p offset n` | `Ok` the `n` bytes at `offset` (a copy) |

Both give `Err msg` outside the memory, or for a program started without
it. The memory stays readable after the program exits.

The program finds it in its environment: `MILANG_SHARED` is
`HANDLE:SIZE`, an inherited file descriptor (Linux, macOS) or handle
(Windows) and the size in bytes. In C:

```c
long long h; unsigned long long n;
sscanf(getenv("MILANG_SHARED"), "%lld:%llu", &h, &n);
char *mem = mmap(NULL, n, PROT_READ | PROT_WRITE, MAP_SHARED, (int)h, 0);
// Windows: MapViewOfFile((HANDLE)(intptr_t)h, FILE_MAP_ALL_ACCESS, 0, 0, n)
```

Nothing orders the two sides' reads and writes but the messages on the
pipe: write, then say so; read once told. Use halves (or a ring) of the
memory to write one part while the program reads another.

## Time

```milang
now = world.time.now 0             -- wall clock: seconds since the Unix epoch (Float)
t0 = world.time.monotonic 0        -- seconds from an arbitrary start; never goes backwards
world.time.sleep 0.25              -- pause (seconds, Int or Float)
```

Use `monotonic` to measure elapsed time and `now` for timestamps.

## Tasks

`world.task.spawn f` starts `f world` running at the same time as the rest
of the program, and gives back a `Task`; `world.task.await t` waits for it
and gives its result.

```milang
fetch name w =
  w.io.println ("fetching " + name)
  w.time.sleep 1
  len name

main world =
  a = world.task.spawn (fetch "first")
  b = world.task.spawn (fetch "second")
  world.io.println (world.task.await a + world.task.await b)   -- after about 1 second, not 2
```

Unlike `par`, whose halves must be pure, a task may use the world's
effects; output from tasks running at once comes out in some order, a line
at a time. The task's function gets the world it is given, so a function
can hand a task less than all of it (`world.task.spawn (\w -> work world.io)`).

- A task is awaited once, by the task (or `main`) that spawned it.
- An error in a task stops the program, as an error anywhere does.
- Tasks still running when `main` returns are stopped.

### Cancelling a task

`world.task.cancel t` asks a task to stop. It stops where it next waits
(`await`, `send`, `recv`, `sleep`, the web's `fetch` and `page.recv`) or at
the head of a loop, so a task computing in a loop stops too. A `try` it is
in does not catch the cancel: the task ends, and `await` of it is an error,
`"task.await: the task was cancelled"` (which a `try` around the `await`
catches).

```milang
tick w =
  w.time.sleep 0.25
  w.io.println "tick"
  tick w

main world =
  ticker = world.task.spawn tick
  world.time.sleep 1
  world.task.cancel ticker
  (world.task.try (\w -> w.task.await ticker)) ->
    Ok = world.io.println "it finished first"
    Err = world.io.println "stopped"
```

- Only the task (or `main`) that spawned a task can cancel it; cancelling
  one that is done already does nothing.
- Cancelling stops that task only: tasks it spawned go on.
- A task can stop only where it checks: a call into C that takes a long
  time ends first. With `--threads async` on the web, tasks take turns
  only where they wait, so a loop that never waits keeps the others
  (and the canceller) from running.

### Channels

A channel carries values from one task to another, in the order sent:

```milang
produce ch n w =
  w.task.send ch n
  if (n == 0) (w.task.close ch) (produce ch (n - 1) w)

total ch acc w = (w.task.recv ch) ->
  Nothing = acc                      -- closed, and nothing left in it
  Just v = total ch (acc + v) w

main world =
  ch = world.task.channel 0
  p = world.task.spawn (produce ch 100)
  world.io.println (total ch 0 world)   -- 5050
  world.task.await p
```

- `world.task.channel n` makes a channel holding at most `n` values;
  `world.task.channel 0` makes one with no limit. Any number of tasks may
  send to it and receive from it.
- `world.task.send ch v` adds `v`, first waiting for room if the channel is
  full.
- `world.task.recv ch` waits for a value: `Just v`, or `Nothing` once the
  channel is closed and every value sent has been received.
- `world.task.recv' ch secs` waits at most `secs` seconds: `Just v`, or
  `Nothing` if none came (or the channel is closed and empty). With `0` it
  does not wait at all, so a loop can take what has come and go on.
- `world.task.close ch` closes it; sending to a closed channel is an error.

A value sent may be anything, functions and lazy values included (a lazy
value is evaluated by whoever uses it), except a C pointer with a finalizer.
A channel with no limit lets a task that sends faster than another
receives run ahead, holding everything it sent; a limit makes it wait
instead.

Compiled programs run each task on a thread of its own (threads are kept for
later tasks). A task reads the values it was spawned with where they are;
a value sent through a channel is copied for the task receiving it (the
sending task's memory goes on changing as it collects garbage). The
interpreter shares values both ways, since none can change. The interpreter runs tasks as lightweight threads of its
own, with the same results. Where threads are not available (Windows, for
now) a task runs to its end when it is spawned, so a task receiving from a
channel finds only what was sent before it was spawned (an empty channel, or a
full one to send to, is an error there, rather than a wait that could
never end).

## Randomness

```milang
seed = world.random.seed 0         -- a non-negative Int from the OS entropy source
key = world.random.bytes 32        -- a String of 32 random bytes
```

Both read the operating system's secure random source. For many random
numbers, seed a pseudo-random generator (milang-bits' `random` package)
with `world.random.seed 0`, which also makes runs reproducible when you
fix the seed instead.

## Command-Line Arguments and Environment

`world.argv` is an inert list — it does not perform IO, so it is always available:

```milang
main world =
  world.io.println (len world.argv)
```

`world.getEnv` reads an environment variable by name, giving `Just` the
value or `Nothing` if it is unset:

```milang
home = default "/" (world.getEnv "HOME")
```

## Capability Restriction

Because capabilities are just record `fields`, you can restrict what a helper function can do by passing only the sub-record it needs:

```milang,run
greet io = io.println "hello from restricted IO"

main world =
  greet world.io
```

`greet` receives `world.io` and can print, but it structurally cannot access `world.process` — there is no way for it to execute shell commands or exit the process.

## Errors

`error msg` stops the program with a message on stderr and exit status 1.
If the compiler can see that a top-level constant always reaches an
`error`, it reports it at compile time instead:

```milang
positive n = if (n > 0) n (error ("expected a positive number, got " + toString n))
```

`world.task.try f` runs `f world` and gives `Ok value`, or `Err msg` when an
error would have stopped the program (an `error`, a division by zero, a
match with no case, and so on):

```milang
parseAll text w = map (\line -> positive (default 0 (toInt line))) (split text "\n")

main world =
  r = world.task.try (parseAll "3\n-1\n4")
  world.io.println (r ->
    Ok = "all positive"
    Err = "rejected: " + r.msg)     -- rejected: expected a positive number, got -1
```

Which error is reported, when there could be several, depends on the order
things are evaluated in; that is why `try` is an effect (part of
`world.task`) and pure code cannot catch errors. Anything `f` did before the
error (printing, writing files) stays done. An error in a `par` half, or in
a task `f` spawned, still stops the program, and so does `process.exit`;
a stack overflow cannot be recovered from.

## Exit Code

The return value of `main` is used as the process exit code. An integer is used directly; any non-integer value (record, string, etc.) defaults to exit code 0.

```milang,run
main world =
  world.io.println "exiting with code 0"
```

## Script Mode

When a file has no `main` binding that takes a parameter, milang runs in script mode: every top-level binding is evaluated and printed.

```milang,run
x = 6 * 7
y = x + 1
greeting = "hello"
```

This is useful for quick calculations and exploring the language without writing a full `main` function.

## Auto-Monad Spine

You do not need monads or do-notation in milang. The compiler automatically tracks which expressions are *`world`-tainted* (they transitively reference `world`). Impure expressions are guaranteed to execute in the order they appear in the source. Pure expressions can float freely, opening the door for future optimizations. The result is imperative-looking code that is safe and predictable.
