// The book's examples, run in the page: each block of milang code with its
// output below it gets a ▶ button, which compiles and runs the code (edited
// or not) with the milang compiler built for WebAssembly (repl/, loaded the
// first time a button is pressed) and shows what it gives in the output's
// place; ↺ puts both back. The Try milang chapter's REPL uses the same
// compiler (milangCompiler below).
(function () {
  'use strict';
  const root = typeof path_to_root === 'string' ? path_to_root : '';
  let compiler = null;
  // (where what the compiler writes goes: the block or REPL being run)
  let sink = { out: () => {}, err: () => {} };

  // The compiler, loaded once: { run(src), eval(text) }, writing to sink
  window.milangCompiler = function () {
    if (!compiler) {
      compiler = import(new URL(root + 'repl/milang-repl.mjs', document.baseURI).href)
        .then((m) => m.createRepl({
          wasm: new URL(root + 'repl/milang.wasm', document.baseURI),
          stdout: (s) => sink.out(s),
          stderr: (s) => sink.err(s),
        }));
      compiler.catch(() => { compiler = null; });
    }
    return compiler;
  };
  window.milangSink = function (s) { sink = s; };

  function outputAfter(pre) {
    let n = pre.nextElementSibling;
    while (n && n.tagName !== 'PRE') n = n.nextElementSibling;
    return n && n.querySelector('code.language-text.output, code.output') ? n : null;
  }

  function setup(code) {
    const pre = code.closest('pre');
    const outPre = outputAfter(pre);
    if (!pre || !outPre) return;
    const outCode = outPre.querySelector('code');
    const original = { code: code.textContent, out: outCode.textContent };
    code.setAttribute('contenteditable', 'plaintext-only');
    code.setAttribute('spellcheck', 'false');
    // (keys typed here are text, not the book's shortcuts: ← and → would
    // turn the page)
    code.addEventListener('keydown', (e) => e.stopPropagation());
    code.classList.add('milang-editable');
    outPre.classList.add('milang-output');

    let buttons = pre.querySelector('.buttons');
    if (!buttons) {
      buttons = document.createElement('div');
      buttons.className = 'buttons';
      pre.insertBefore(buttons, pre.firstChild);
    }
    const run = document.createElement('button');
    run.className = 'fa milang-run-button';
    run.title = 'Run this example in the page (you can edit it first)';
    run.setAttribute('aria-label', run.title);
    run.textContent = '▶';
    const reset = document.createElement('button');
    reset.className = 'fa milang-reset-button';
    reset.title = 'Put the example and its output back';
    reset.setAttribute('aria-label', reset.title);
    reset.textContent = '↺';
    reset.hidden = true;
    buttons.prepend(reset);
    buttons.prepend(run);

    reset.addEventListener('click', () => {
      code.textContent = original.code;
      outCode.textContent = original.out;
      outPre.classList.remove('milang-ran', 'milang-failed');
      reset.hidden = true;
    });
    run.addEventListener('click', async () => {
      run.disabled = true;
      reset.hidden = false;
      outCode.textContent = compiler ? 'running…' : 'loading the compiler (about 2 MB, once)…';
      let out = '', err = '';
      try {
        const c = await window.milangCompiler();
        outCode.textContent = 'running…';
        sink = { out: (s) => { out += s; }, err: (s) => { err += s; } };
        await c.run(code.textContent);
        outCode.textContent = (out + err).replace(/\n$/, '') || '(no output)';
        outPre.classList.toggle('milang-failed', err !== '' && out === '');
        outPre.classList.add('milang-ran');
      } catch (e) {
        outCode.textContent = 'the compiler could not be loaded here (' + e + ')';
        outPre.classList.add('milang-failed');
      } finally {
        run.disabled = false;
      }
    });
  }

  function init() {
    document.querySelectorAll('code.language-milang.runnable').forEach(setup);
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init);
  else init();
})();
