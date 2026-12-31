// milang's REPL in a page: the compiler, built for WebAssembly, as a
// module. createRepl loads it; repl.eval(text) runs one input (an
// expression, definitions, or a command such as :reset) in the session
// the inputs before it built, and resolves when it is done. What the
// input shows goes to stdout, its errors and warnings to stderr.
import { wasiImports } from './wasi.mjs';
import jsffi from './ghc_wasm_jsffi.js';

export async function createRepl({ wasm = new URL('./milang.wasm', import.meta.url), stdout, stderr }) {
  const wasi = wasiImports({ stdout, stderr });
  const exportsRef = {};
  const imports = { wasi_snapshot_preview1: wasi.imports, ghc_wasm_jsffi: jsffi(exportsRef) };
  const { instance } = typeof wasm === 'object' && wasm instanceof WebAssembly.Module
    ? { instance: await WebAssembly.instantiate(wasm, imports) }
    : await WebAssembly.instantiateStreaming(fetch(wasm), imports);
  Object.assign(exportsRef, instance.exports);
  wasi.setMemory(instance.exports.memory);
  instance.exports._initialize();
  // (one input at a time: each waits for the one before)
  let last = Promise.resolve();
  return {
    eval(text) {
      last = last.then(() => instance.exports.replEval(text)).catch((e) => stderr(`internal error: ${e}\n`));
      return last;
    },
  };
}
