[Header 1 ("try-milang", ["unnumbered"], []) [Str "Try milang"], Para [Str "The milang compiler, running in your browser (built for WebAssembly: it", SoftBreak, Str "loads, about 2 MB, when you first run something). Type an expression to see", SoftBreak, Str "its value, or definitions to keep them for what you type next. ", Code ("", [], []) "world", Str " is", SoftBreak, Str "here as it is to a program compiled for the web (", Code ("", [], []) "--target web", Str "):", SoftBreak, Code ("", [], []) "world.io.println", Str " prints, and what a page does not have, such as files, is", SoftBreak, Str "a compile error. See ", Link ("", [], []) [Str "REPL"] ("/home/runner/work/milang/milang/docs-out/pandoc/single/src/guides/repl.md#repl", ""), Str " for what the REPL does, and", SoftBreak, Link ("", [], []) [Str "Hello World"] ("/home/runner/work/milang/milang/docs-out/pandoc/single/src/guides/hello-world.md#hello-world", ""), Str " to start writing programs."], Div ("", ["milang-repl"], []) [RawBlock (Format "html") "
  ", Div ("milang-repl-out", ["milang-repl-out"], [("aria-live", "polite")]) [], RawBlock (Format "html") "
  ", Div ("", ["milang-repl-prompt"], []) [RawBlock (Format "html") "
    ", Plain [Span ("", [], []) [RawInline (Format "html") "λ&gt;"], RawInline (Format "html") "
    ", RawInline (Format "html") "<textarea id=\"milang-repl-in\" rows=\"1\" spellcheck=\"false\" autocapitalize=\"off\" autocomplete=\"off\" aria-label=\"milang input\" placeholder=\"an expression or a definition (Enter runs it)\">", RawInline (Format "html") "</textarea>", RawInline (Format "html") "
  "]]], Div ("milang-repl-examples", ["milang-repl-examples"], []) [], Para [Str "Enter runs what you typed. Shift+Enter, or a line ending in ", Code ("", [], []) "=", Str ", ", Code ("", [], []) "->", Str " or an", SoftBreak, Str "open bracket, goes on to another line, and an empty line then runs it. ↑ and", SoftBreak, Str "↓ recall earlier inputs; ", Code ("", [], []) ":env", Str " lists the names defined, ", Code ("", [], []) ":reset", Str " forgets", SoftBreak, Str "them."], Para [Str "Every example in this book that shows its output also has a ▶ button: it", SoftBreak, Str "runs the example here, in the page, and you can edit the example first."], RawBlock (Format "html") "<script>", RawBlock (Format "html") "
(function () {
  const out = document.getElementById('milang-repl-out');
  const input = document.getElementById('milang-repl-in');
  const examples = [
    'map (\\x -> x * x) (range 1 11)',
    'fact n = if (n <= 1) 1 (n * fact (n - 1))',
    'fact 30',
    'world.io.println \"hello from milang\"',
    'm = import \"std/math\"',
    'm.sqrt 2.0',
    'area s = s ->\\n  Circle = 3.14159 * s.r * s.r\\n  Rect = s.w * s.h\\n',
    'Shape = {Circle r; Rect w h}',
    '[area (Circle 1.0), area (Rect (w = 2.0; h = 3.0))]',
  ];
  function show(text, cls) {
    const div = document.createElement('div');
    div.className = cls;
    div.textContent = text;
    out.appendChild(div);
    out.scrollTop = out.scrollHeight;
  }
  const history = [];
  let hpos = 0, busy = false;
  async function run(text) {
    if (busy) return;
    busy = true;
    text.replace(/\\n+$/, '').split('\\n').forEach((l, i) => show(l, i ? 'in more' : 'in'));
    history.push(text); hpos = history.length;
    if (!window.milangReplLoaded) show('loading the compiler…', 'note');
    let o = '', e = '';
    try {
      const c = await window.milangCompiler();
      if (!window.milangReplLoaded) { out.lastChild.remove(); window.milangReplLoaded = true; }
      window.milangSink({ out: (s) => { o += s; }, err: (s) => { e += s; } });
      await c.eval(text);
      if (o) show(o.replace(/\\n$/, ''), 'val');
      e.split('\\n').filter(Boolean).forEach((l) => show(l, l.startsWith('warning') ? 'warn' : 'err'));
    } catch (err) {
      show('the compiler could not be loaded here (' + err + ')', 'err');
    }
    busy = false;
    input.focus();
  }
  function continues(line) {
    const t = line.trimEnd();
    const opens = (t.match(/[([{]/g) || []).length, closes = (t.match(/[)\\]}]/g) || []).length;
    return !t.trim().startsWith(':') &&
      (/(=|->|\\|\\(|\\[|\\{|,|\\+|-|\\*|\\/|\\|>|&&|\\|\\|)$/.test(t) || opens > closes);
  }
  function resize() { input.style.height = 'auto'; input.style.height = input.scrollHeight + 'px'; }
  for (const ex of examples) {
    const b = document.createElement('button');
    b.textContent = ex.split('\\n')[0] + (ex.includes('\\n') ? ' …' : '');
    b.title = ex;
    b.addEventListener('click', () => run(ex));
    document.getElementById('milang-repl-examples').appendChild(b);
  }
  input.addEventListener('input', resize);
  input.addEventListener('keydown', (e) => {
    e.stopPropagation();   // (not the book's keyboard shortcuts)
    if (e.key === 'Enter' && !e.shiftKey) {
      const text = input.value, lines = text.split('\\n');
      if ((lines.length > 1 || continues(lines[0])) && lines[lines.length - 1].trim() !== '') return;
      e.preventDefault();
      if (!text.trim()) return;
      input.value = ''; resize();
      run(text);
    } else if ((e.key === 'ArrowUp' || e.key === 'ArrowDown') && !input.value.includes('\\n')) {
      e.preventDefault();
      hpos = Math.max(0, Math.min(history.length, hpos + (e.key === 'ArrowUp' ? -1 : 1)));
      input.value = history[hpos] || ''; resize();
    }
  });
  show('milang REPL: :help for commands', 'note');
})();
", RawBlock (Format "html") "</script>"]