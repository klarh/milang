import { readFileSync } from 'node:fs';
import { createRepl } from './milang-repl.mjs';
// (node web-repl/test.mjs, after web-repl/build.sh: the module run with
// node's WebAssembly, as a page runs it; each input's output, and the text
// its errors must contain. Exits 1 if any differ.)
let out = '', err = '';
const wasm = await WebAssembly.compile(readFileSync(new URL('./milang.wasm', import.meta.url)));
const t0 = performance.now();
const repl = await createRepl({ wasm, stdout: (s) => { out += s; }, stderr: (s) => { err += s; } });
console.log('loaded in', Math.round(performance.now() - t0), 'ms');

// [input, its output, text its errors contain ('' for none)]
const session = [
  ['1 + 2', '3\n', ''],
  ['x = 3', '', ''],
  ['f y = y * x', '', ''],
  ['f 5', '15\n', ''],
  ['x = x + 1', '', ''],
  ['x', '4\n', ''],
  ['f 5', '15\n', ''],
  ['world.io.println "hello from the page"', 'hello from the page\n', ''],
  ['m = import "std/math"', '', ''],
  ['m.sqrt 4.0', '2\n', ''],
  ['area s = s ->\n  Circle = 3 * s.r * s.r\n  Rect = s.w * s.h', '', ''],
  ['Shape = {Circle r; Rect w h}', '', ''],
  ['area (Rect (w = 2; h = 5))', '10\n', ''],
  ['nosuch', '', 'undefined name: nosuch'],
  ['world.fs.read.file "x"', '', 'not available on the web target'],
  ['h = import "math.h"', '', 'has no C headers'],
  [':reset', null, ''],
  ['x', '', 'undefined name: x'],
];
// [program, its output, text its errors contain]
const programs = [
  ['x = 2 + 3\ny = x * 2\n', 'x = 5\ny = 10\n', ''],
  ['main world =\n  world.io.println "hi"\n  world.io.println (len [1, 2, 3])\n', 'hi\n3\n', ''],
  ['main world =\n  world.io.println (nosuch 1)\n', '', 'undefined name: nosuch'],
  ['x = = 1\n', '', "unexpected '='"],
  ['main world =\n  world.process.exit 3\n', '', '(exit status 3)'],
];

let failed = 0;
async function check(kind, input, want, wantErr, go) {
  out = ''; err = '';
  const t = performance.now();
  await go(input);
  const ok = (want === null || out === want) && (wantErr ? err.includes(wantErr) : err === '');
  if (!ok) failed++;
  console.log(ok ? 'ok  ' : 'FAIL', kind, JSON.stringify(input), Math.round(performance.now() - t) + 'ms',
    ok ? '' : `\n     out ${JSON.stringify(out)} (want ${JSON.stringify(want)})\n     err ${JSON.stringify(err)} (want ${JSON.stringify(wantErr)})`);
}
for (const [i, w, e] of session) await check('eval', i, w, e, (s) => repl.eval(s));
for (const [p, w, e] of programs) await check('run ', p, w, e, (s) => repl.run(s));
console.log(failed ? `${failed} failed` : 'all passed');
process.exit(failed ? 1 : 0);
