// milang's REPL in a page: the compiler, built for WebAssembly, as a
// module. createRepl loads it; repl.eval(text) runs one input (an
// expression, definitions, or a command such as :reset) in the session
// the inputs before it built, and resolves when it is done; repl.run(src)
// compiles and runs a whole program, as milang run --interpret runs a
// file (example.mi). What they show goes to stdout, errors and warnings
// to stderr.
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
    run(src) {
      last = last.then(() => instance.exports.runProgram(src)).catch((e) => stderr(`internal error: ${e}\n`));
      return last;
    },
  };
}
