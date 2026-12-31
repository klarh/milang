# milang's REPL in a page

The milang compiler built for WebAssembly with GHC's wasm backend: a page
loads it and calls `replEval` for each input, as `milang repl` reads them.
The session is the same (see docs/src/guides/repl.md), compiled for the
web target, so `world` has what a page's program has.

- `build.sh`: builds `milang.wasm` and `ghc_wasm_jsffi.js` (needs
  [ghc-wasm-meta](https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta);
  `GHC_WASM` its install, by default `~/.ghc-wasm`)
- `milang-repl.mjs`: `createRepl({stdout, stderr})` loads it; `repl.eval(text)`
  runs one input
- `wasi.mjs`: the WASI functions it imports (no files: standard output and
  error go to the page)
- `index.html`: the page
- `test.mjs`: the module run in node

Serve the directory (any static server: `.wasm` as `application/wasm`)
and open `index.html`.
