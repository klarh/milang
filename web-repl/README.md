# milang in a page

The milang compiler built for WebAssembly with GHC's wasm backend. A page
loads it and calls `replEval` for each REPL input, as `milang repl` reads
them, or `runProgram` for a whole program, as `milang run --interpret`
runs a file. Both compile for the web target, so `world` has what a page's
program has; imports of C headers, URLs and git repositories are refused
(the module has no C headers and fetches nothing).

- `build.sh`: builds `milang.wasm` and `ghc_wasm_jsffi.js` (needs
  [ghc-wasm-meta](https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta);
  `GHC_WASM` its install, by default `~/.ghc-wasm`; CI uses the commit and
  flavour in `.github/workflows/build.yml`)
- `milang-repl.mjs`: `createRepl({stdout, stderr})` loads it;
  `repl.eval(text)` runs one REPL input, `repl.run(source)` a program
- `wasi.mjs`: the WASI functions it imports (no files: standard output and
  error go to the page)
- `index.html`: a REPL page of its own
- `test.mjs`: checks the module in node (`node web-repl/test.mjs`)

Serve the directory (any static server: `.wasm` as `application/wasm`)
and open `index.html`. The book uses the same files (`make docs` copies
them to `repl/`): its Try milang chapter is the REPL, and its examples'
▶ buttons call `run`. Each release attaches them as `milang-wasm.tar.gz`,
and CI deploys the book, with them, to GitHub Pages.
