import { readFileSync } from 'node:fs';
import { createRepl } from './milang-repl.mjs';
// (node web-repl/test.mjs, after web-repl/build.sh: the REPL module run
// with node's WebAssembly, as a page runs it)
const out = [], err = [];
const wasm = await WebAssembly.compile(readFileSync(new URL('./milang.wasm', import.meta.url)));
const t0 = performance.now();
const repl = await createRepl({ wasm, stdout: (s) => out.push(s), stderr: (s) => err.push(s) });
console.log('loaded in', Math.round(performance.now() - t0), 'ms');
const inputs = ['1 + 2', 'x = 3', 'f y = y * x', 'f 5', 'x = x + 1', 'x', 'f 5',
  'world.io.println "hello from the page"', 'l = import "std/list"', 'm = import "std/math"', 'm.sqrt 2.0',
  'area s = s ->\n  Circle = 3 * s.r * s.r\n  Rect = s.w * s.h', 'Shape = {Circle r; Rect w h}', 'area (Rect (w = 2; h = 5))',
  'nosuch', 'line = world.io.readLine ""', 'line', 'world.random.int 10 < 10', 'world.fs.read "x"', ':env', ':reset', 'x'];
for (const i of inputs) {
  out.length = 0; err.length = 0;
  const t = performance.now();
  await repl.eval(i);
  console.log(JSON.stringify(i), '->', JSON.stringify(out.join('')), err.length ? 'ERR ' + JSON.stringify(err.join('')) : '', Math.round(performance.now() - t) + 'ms');
}
