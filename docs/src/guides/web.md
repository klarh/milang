# The Web

`--target web` compiles a program for the web: the same C as a native
program, built with [emscripten](https://emscripten.org) (`emcc`) into
WebAssembly, with the JavaScript that runs it in a browser or in node.

```bash
milang compile --target web app.mi -o app.js     # a program for node: node app.js args
milang compile --target web app.mi -o app.mjs    # a module, whose run() runs the program
milang compile --target web app.mi -o app.html   # a page that runs it (app.mjs, app.wasm beside it)
milang compile --target web app.mi -o app.c      # the C, as emcc is given it
milang run --target web app.mi -- args           # built for node, and run there
```

It needs `emcc` on `PATH` (or `--cc`), and `milang run` needs `node`.

## The web's world

A program on the web has no files, no other programs, no standard input
and no environment, and its `world` has none of them. It has the page, and
the network:

| | native | web |
|---|---|---|
| `world.io` | `println`, `print`, `eprintln`, `eprint`, `readLine`, `readAll` | `println`, `print`, `eprintln`, `eprint` |
| `world.fs` | yes | — |
| `world.process` | `exec`, `run`, `spawn`, …, `exit` | `exit` |
| `world.getEnv` | yes | — |
| `world.argv`, `world.time`, `world.random`, `world.task` | yes | yes |
| `world.page` | — | `set`, `send`, `serve`; `recv` with `--threads async` or `workers` |
| `world.fetch` | — | with `--threads async` or `workers` |

Using what the web has not is a compile error:

```text
error: app.mi:3:1: main: world.fs.read.file is not available on the web target
```

and `compiles` sees the web's world, so a program can do without what is
not there (see [The Compiler, from Code](../language/compiler.md)):

```milang
readConfig world path = if (compiles #(world.fs.read.file)) \
  (world.fs.read.file path) \
  (Err (msg = "no files on the web"))
```

`build.target` is `"web"` (`build.os` `"web"`, `build.arch` `"wasm32"`), and
`milang.features` lists the web's world, so a package that needs
`world.fs` says so through `compat.require` before anything else fails.

## The page and the network

`world.page.set (id; html)` puts `html` in the page's element `id`. When
the page has no element with that id, one is made, at the end of the
element `milang-page` (the page `-o app.html` makes has one) or else of
the body. It is `Ok`, or `Err` where there is no page (in node, unless
`run()` was given a handler for `"set"`: see below).

```milang
main world =
  _ = world.page.set (id = "title"; html = "<h1>Results</h1>")
  world.page.set (id = "count"; html = "<p>" + toString (len world.argv) + " arguments</p>")
```

The html is put in as it is: text from elsewhere (what a fetch brought
back, say) has to be escaped first, or it can run script on the page.

`world.fetch (url; method; headers; body)` asks for `url` and waits for
the answer: `Ok (status; headers; body)`, whatever the status (a 404 is an
`Ok`), or `Err (msg)` when there is no answer at all (no network, a
refused connection, or a page's browser not allowing it: see CORS). Only
`url` is needed; `method` is `"GET"` unless given, `headers` a list of
`(name; value)`, and `body` a string. The answer's `headers` are the same
kind of list, their names in lower case.

```milang
main world =
  (world.fetch (url = "data.json")) ->
    Ok {value} = if (value.status == 200) \
      (world.io.println value.body) \
      (world.io.eprintln ("status " + toString value.status))
    Err {msg} = world.io.eprintln msg
```

```milang
send world text = world.fetch (url = "/api/notes"; method = "POST"
  headers = [(name = "Content-Type"; value = "text/plain")]; body = text)
```

A fetch waits for its answer, so it needs something that can wait: it is
in the world with `--threads async` or `--threads workers`, and without
them using it is a compile error. Other tasks go on while one waits, so
fetches can run side by side:

```milang
main world =
  ts = map (\u -> world.task.spawn (\w -> w.fetch (url = u))) ["a.json", "b.json"]
  map (\t -> world.task.await t) ts
```

On a page, a relative `url` is relative to the program's `.mjs`. In
node, a `url` has to be complete (`http://...`).

## Talking with the page

Beyond `set`, the page and the program exchange messages, and core gives
them no meaning: what a message does is up to the JavaScript that handles
it, which packages bring (see [JavaScript in packages](#javascript-in-packages)).
How a program reacts to clicks and keys, renders, or keeps its state (an
Elm-like update loop, a mailbox, FRP) is a library's choice, not the
language's.

- `world.page.send (kind; data)`: `data` to the page's handler for `kind`.
  `Ok`, or `Err` when nothing handles `kind`.
- `world.page.recv timeout`: the next message from the page, `Just (kind;
  data)`, waiting up to `timeout` seconds for one (less than 0: as long as
  it takes), or `Nothing` if none came. Messages wait in order until taken.
  It waits, so it needs `--threads async` or `workers`.
- `world.page.serve (state; step)`: the program goes on as the messages
  come, each making the next state: `step world state message`. It never
  returns; the program ends with `world.process.exit`, or an error. It
  works without threads too: `main` returns, and the page calls in with
  each message.

```milang
step world n msg =
  next = if (msg.kind == "inc") (n + 1) (n - 1)
  _ = world.page.set (id = "count"; html = toString next)
  next
main world = world.page.serve (state = 0; step = step)
```

Data goes as JavaScript values, and comes back as milang ones:

| milang | JavaScript |
|---|---|
| `Int` | a number (beyond ±2^53, a `BigInt`) |
| `Float` | a number |
| a string | a string |
| a list | an array |
| `True`, `False` | `true`, `false` |
| a record | an object (a constructor's name as `$tag`: `Just 3` is `{$tag: "Just", val: 3}`) |

Back, a whole number is an `Int` and `null` or `undefined` is `Nothing`.
Functions cannot go either way.

On the page's side, each handler is `(data, kind) => ...`, and the program
is sent a message with `post(kind, data)`: see `run()` below, and the page
scripts' `milang`.

## JavaScript in packages

A package brings JavaScript as it brings C, through `import'`:

```milang
ui = import' "ui.h" ((
  page = ["events.page.js"]    -- for the page's side
  js = ["dom.js"]              -- JS libraries for the program's side
))
```

As `ui.c` comes with `ui.h` when it is next to it, so do `ui.page.js` and
`ui.js`. The paths are relative to the importing file, as `src` is; a
native build leaves them out.

- **Page scripts** run on the page (not in the program's worker), once per
  `run()`, as the body of a function given `milang` (the files of one
  `page` list, in order, as one body: a vendored library and the script
  using it share a scope): `milang.on(kind, (data,
  kind) => ...)` handles a kind the program sends, and `milang.post(kind,
  data)` sends to the program.

  ```js
  // events.page.js: data-on-click="name" posts (kind = "click"; data = (name; id))
  document.addEventListener("click", (e) => {
    const el = e.target.closest("[data-on-click]");
    if (el) milang.post("click", { name: el.dataset.onClick, id: el.id || "" });
  });
  ```

- **JS libraries** are emscripten's (`emcc --js-library`): functions the
  program's C calls, declared in the header. They run with the program, so
  in its worker on a page: they have no `document`.

  ```js
  // dom.js
  addToLibrary({ js_now_ms: () => Date.now() });
  ```

  ```c
  // ui.h
  double js_now_ms(void);
  ```

A header can also carry JavaScript inline, with emscripten's `EM_JS`.

## Running it

**In node**, `app.js` runs as a program: `node app.js a b`, its exit status
the program's.

**A module**, `app.mjs`, exports `run`:

```js
import { run } from "./app.mjs";
const { status } = await run({
  args: ["a", "b"],                       // world.argv, after the program's name
  onOutput: (line) => console.log(line),  // world.io.println / print, a line at a time
  onError: (line) => console.error(line), // eprintln / eprint
});
```

On a page the program runs in a Web Worker of its own, so the page goes on
while it works (`worker: false` runs it on the page's thread instead). In
node it runs where `run` is called; its exit is its status, not the node
process's.

`handlers: { kind: (data, kind) => ... }` handles what the program sends,
along with (and over) those of the page and its page scripts: in node,
`handlers: { set: (d) => ... }` takes `world.page.set`'s calls. `run()`'s
result has `post(kind, data)`, to send the program a message:

```js
const r = run({ handlers: { show: (d) => console.log(d) } });
r.post("click", { name: "inc" });
const { status } = await r;
```

**A page**, `app.html`, runs the program and shows its output. Its
arguments come from the page's address: `app.html?arg=a&arg=b`. A page
that imports a module has to be served over HTTP (browsers do not load
modules from `file://`): `python -m http.server` in its directory will do.

## Threads

`--threads` chooses how a web program's tasks and `par` run:

- **`none`** (the default): no threads. `par` evaluates one half, then the
  other. A task runs when it is spawned, to its end, so a task that waits
  for another (a `recv` on an empty channel) stops the program with an
  error. Runs anywhere.
- **`workers`**: threads, as Web Workers, as natively. The page has to be
  *cross-origin isolated*: served with the headers
  `Cross-Origin-Opener-Policy: same-origin` and
  `Cross-Origin-Embedder-Policy: require-corp` (node needs nothing).
- **`async`**: tasks take turns on one thread (through emscripten's
  Asyncify): a task gives way where it would wait (`await`, `recv`, a `send`
  to a full channel, `sleep`), so tasks that wait for each other work,
  anywhere. A task in a loop that never waits keeps the others from
  running (and from cancelling it). `par` evaluates one half, then the other. Every task waiting
  for another, with none able to go on, is reported as a deadlock. The
  program is larger and somewhat slower.

## Limits

- **Recursion depth.** WebAssembly's calls use the JavaScript engine's own
  call stack, which a page cannot make larger: a recursion that is not a
  tail call can go some tens of thousands deep (natively, millions).
  Deeper is reported as a stack overflow.
- **Memory.** A program has at most 4 GB. Each task keeps its heap until
  it is awaited, and on the web all of it counts: many tasks alive at once
  use more memory than natively.
- **C libraries.** A program's own C sources are compiled with `emcc` too;
  libraries the system provides natively (`-lSDL2`, …) have to exist for
  emscripten, and most do not.
- **Output** comes a line at a time: `print` without a newline shows when
  the line is finished, or the program ends.
