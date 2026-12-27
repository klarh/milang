// milang (--target web, a .mjs): run the program.
//
//   import { run } from "./app.mjs";
//   const r = run({ args: ["x"], onOutput: line => ..., onError: line => ...,
//                   handlers: { kind: (data, kind) => ... } });
//   r.post("kind", data);            // to the program: world.page.recv, page.serve
//   const { status } = await r;
//
// On a page, the program runs in a Web Worker of its own (worker: false
// runs it on the page's thread, which it then holds while it works); in
// node and in a worker, where it is called. Output comes a line at a time.
//
// world.page.send (kind; data) calls the handler for kind with data (as
// JavaScript: see the runtime's mi_json_out). On a page, the handlers are
// "set" (world.page.set: the element id's contents, the element made at the
// end of #milang-page or the body if there is none), those of the page
// scripts the program's imports bring (each a function body, given milang:
// milang.on(kind, fn), milang.post(kind, data)), then opts.handlers.
const MILANG_PROGRAM = __MILANG_PROGRAM__;
const MILANG_PAGE_SCRIPTS = __MILANG_PAGE_SCRIPTS__;

export function run(opts = {}) {
  const args = (opts.args || []).map(String);
  const onOutput = opts.onOutput || ((line) => console.log(line));
  const onError = opts.onError || ((line) => console.error(line));
  const inPage = typeof window !== "undefined" && typeof document !== "undefined";
  const handlers = {};
  let deliver = null;
  const early = [];   // (posted before the program started)
  const post = (kind, data) => { if (deliver) deliver(String(kind), data); else early.push([String(kind), data]); };
  if (inPage) {
    handlers.set = (d) => setOnDocument(String(d.id), String(d.html));
    const milang = { on: (kind, fn) => { handlers[kind] = fn; }, post };
    for (const script of MILANG_PAGE_SCRIPTS) script(milang);
  }
  Object.assign(handlers, opts.handlers || {});
  const handle = (kind, data) => {
    const f = handlers[kind];
    if (!f) return false;
    try { f(data, kind); } catch (e) { onError("page handler " + kind + ": " + ((e && e.message) || e)); }
    return true;
  };
  let p;
  if (inPage && typeof Worker !== "undefined" && opts.worker !== false) {
    p = new Promise((resolve, reject) => {
      const w = new Worker(import.meta.url, { type: "module", name: "milang-run" });
      w.onmessage = (e) => {
        const m = e.data;
        if ("out" in m) onOutput(m.out);
        else if ("err" in m) onError(m.err);
        else if ("send" in m) handle(m.send[0], m.send[1]);
        else if ("status" in m) { w.terminate(); resolve({ status: m.status }); }
        else if ("fail" in m) { w.terminate(); reject(new Error(m.fail)); }
      };
      w.onerror = (e) => { w.terminate(); reject(new Error(e.message || "the program's worker failed")); };
      // (the worker knows which kinds have a handler: send answers at once)
      w.postMessage({ args, kinds: Object.keys(handlers), early: early.splice(0) });
      deliver = (kind, data) => w.postMessage({ post: [kind, data] });
    });
  } else {
    const r = runHere(args, onOutput, onError, (kind) => kind in handlers, handle);
    for (const [k, d] of early.splice(0)) r.deliver(k, d);
    deliver = r.deliver;
    p = r.done;
  }
  p.post = post;
  return p;
}

function setOnDocument(id, html) {
  let el = document.getElementById(id);
  if (!el) {
    el = document.createElement("div");
    el.id = id;
    (document.getElementById("milang-page") || document.body).append(el);
  }
  el.innerHTML = html;
}

// Run the program here: (done, a promise of its end; deliver, a message to
// it). has(kind): a handler for kind; send(kind, data) calls it.
function runHere(args, onOutput, onError, has, send) {
  const moduleArg = {
    thisProgram: MILANG_PROGRAM, noInitialRun: true,
    print: onOutput, printErr: onError,
    miInbox: [],
    miSend: (kind, data) => has(kind) && (send(kind, data), true),
  };
  let instance = null, fail = null;
  const done = new Promise((resolve, reject) => {
    let finished = false;
    // (in node, emscripten sets process.exitCode as the program exits: the
    // program's exit ends the run, not the node process using it)
    const node = typeof process !== "undefined" && process.versions && process.versions.node;
    const savedExitCode = node ? process.exitCode : undefined;
    // (emscripten sets process.exitCode just after onExit: put back after)
    const finish = (status) => {
      if (finished) return;
      finished = true;
      if (node) queueMicrotask(() => { process.exitCode = savedExitCode; });
      resolve({ status });
    };
    fail = (e) => {
      if (e && e.name === "ExitStatus") finish(e.status);
      else if (e !== "unwind") { finished = true; reject(plainError(e)); }
    };
    moduleArg.onExit = finish;
    milangProgram(moduleArg).then((m) => {
      instance = m;
      // (the run ends when the program exits, onExit: callMain may return
      // before, as main waits for a task, runs on a thread of its own, or
      // serves the page)
      try { m.callMain(args); } catch (e) { fail(e); }
    }, (e) => reject(plainError(e)));
  });
  // (a message: into the inbox; a program serving the page without threads
  // takes it at once)
  // (one that comes while the program handles another, from a handler it
  // called, waits: the program takes it when it is done with this one)
  let waking = false;
  const deliver = (kind, data) => {
    moduleArg.miInbox.push([kind, data]);
    if (instance && moduleArg.miServing && !waking) {
      waking = true;
      try { instance._mi_web_serve_wake(); } catch (e) { fail(e); } finally { waking = false; }
    }
  };
  return { done, deliver };
}

// (a recursion too deep for the engine's call stack, the web's limit on
// it, as a stack overflow)
function plainError(e) {
  const msg = String((e && e.message) || e);
  if (/call stack size exceeded|stack overflow/i.test(msg))
    return new Error("stack overflow: the recursion is too deep (on the web, the engine's call stack is the limit)");
  return e instanceof Error ? e : new Error(msg);
}

// (the worker run starts: not one of emscripten's own, em-pthread)
if (typeof window === "undefined" && typeof self !== "undefined" && self.name === "milang-run") {
  let r = null;
  self.onmessage = (e) => {
    const m = e.data;
    if ("post" in m) { if (r) r.deliver(m.post[0], m.post[1]); return; }
    const kinds = new Set(m.kinds);
    r = runHere(m.args, (line) => self.postMessage({ out: line }), (line) => self.postMessage({ err: line }),
                (kind) => kinds.has(kind), (kind, data) => self.postMessage({ send: [kind, data] }));
    for (const [k, d] of m.early) r.deliver(k, d);
    r.done.then((x) => self.postMessage({ status: x.status }), (err) => self.postMessage({ fail: String(err) }));
  };
}
