#!/bin/sh
# Builds the REPL's WebAssembly: the compiler, with GHC's wasm backend
# (https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta; its env sourced,
# or GHC_WASM pointing at the install), into web-repl/milang.wasm and the
# JavaScript the module's exports need (ghc_wasm_jsffi.js).
set -eu
here=$(cd "$(dirname "$0")" && pwd)
. "${GHC_WASM:-$HOME/.ghc-wasm}/env"
cd "$here/../core"
sh gen-version.sh src/Core/Version.hs
wasm32-wasi-cabal build exe:milang-core
wasm=$(wasm32-wasi-cabal list-bin exe:milang-core)
wasm-opt -Oz --enable-bulk-memory --enable-nontrapping-float-to-int --enable-sign-ext \
  --enable-mutable-globals --enable-reference-types --enable-simd --enable-tail-call \
  "$wasm" -o "$here/milang.wasm"
"$(wasm32-wasi-ghc --print-libdir)/post-link.mjs" -i "$wasm" -o "$here/ghc_wasm_jsffi.js"
ls -l "$here/milang.wasm"
