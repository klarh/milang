# Security & Capabilities

Milang's security model is **structural**: if a function does not receive a
capability, it physically cannot use it. There is no global mutable state, no
ambient authority, and no `unsafePerformIO` escape hatch.

## Capability-based IO

All side effects flow through the `world` record that the runtime passes to
`main`. The record contains sub-records — `world.io`, `world.process`, etc. —
each granting access to a specific class of operations.

You restrict a function's power by passing only the sub-record it needs:

```milang
-- greet can print but cannot access the filesystem or exec processes
greet io = io.println "hello"

main world = greet world.io
```

Because `greet` receives `world.io` and nothing else, it is structurally
impossible for it to read files, spawn processes, or access environment
variables. This is milang's equivalent of the principle of least privilege —
enforced by the language, not by convention.

## Remote import pinning

Milang supports importing modules by URL. To prevent supply-chain attacks every
remote import must be *pinned* to a SHA-256 content hash:

```bash
milang pin file.mi
```

This command scans `file.mi` for URL imports, fetches each one, computes its
hash, and records the result. On subsequent compilations the compiler verifies
that the fetched content matches the pinned hash and refuses to proceed if it
does not. A URL import without a pin is refused too. The hash covers the module
and every module it imports in turn.

Remote modules may not pass build options (`flags`, `cc_flags`, `src`,
`include`) to the C compiler, since those can run commands at build time. Only
local files can set them.

Imports can be [computed at compile time](imports.md#computed-imports), but
not in a remote module or a package: there an import's path and options must
be literals. What a remote module fetches stays what its source and its pin
say, and no value computed at compile time can leave the machine in a URL.

## C FFI security

Milang can call C functions via its FFI. Native C code operates outside the
capability model, so FFI is the one place where the structural guarantee can be
bypassed. Two global CLI flags lock this down (they go before the command,
e.g. `milang --no-remote-ffi run app.mi`):

- **`--no-ffi`** — disallow all C FFI imports. The program may only use pure
  milang and the built-in `world` capabilities.
- **`--no-remote-ffi`** — allow C FFI in local `.mi` files but forbid it in any
  module imported by URL (and any module transitively imported from that URL
  module). This lets you trust your own native code while sandboxing third-party
  libraries.

Trust is transitive: if your local file imports a remote module `A`, and `A`
imports a relative module `B`, then `B` is also in the remote trust zone and
subject to `--no-remote-ffi`.

C given to `import'` as a string (`code = src`, and an implementation as
one, `source = impl`) is gated like a header, in the zone of the file the
`import'` is written in. A local file passing it C that a remote library
generated vouches for that code, as for a code generator it ran; `milang
reduce` shows it.

The built-in `world` capabilities and the `std/` modules (including
`std/math`) are not FFI, so they stay available under both flags.

## Structural security summary

| Layer | Mechanism |
|---|---|
| Function-level isolation | Pass minimal `world` sub-records |
| Supply-chain integrity | `milang pin` + SHA-256 verification |
| Native code gating | `--no-ffi`, `--no-remote-ffi` |
| Purity tracking | Compiler tracks `world`-tainted expressions; pure code cannot perform IO |
| Effect declarations | `:~` is checked by following each capability wherever it is passed ([Traits](traits.md)) |

The design principle is simple: the only way to perform a side effect is to hold
the right capability, and capabilities can only travel through explicit function
arguments. The FFI gating flags close the one remaining loophole by controlling
access to native C code.
