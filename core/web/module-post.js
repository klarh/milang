// milang (--target web, a .mjs): run the program.
//
//   import { run } from "./app.mjs";
//   const { status } = await run({ args: ["x"], onOutput: line => ..., onError: line => ... });
//
// On a page, the program runs in a Web Worker of its own (worker: false
// runs it on the page's thread, which it then holds until it is done); in
// node and in a worker, where it is called. Output comes a line at a time.
// world.page.set (id; html) sets the page's element id (made, at the end of
// #milang-page or the body, if there is none); onPage: (id, html) => ...
// does instead (in node, world.page.set is an Err without it).
const MILANG_PROGRAM = __MILANG_PROGRAM__;

export function run(opts = {}) {
  const args = (opts.args || []).map(String);
  const onOutput = opts.onOutput || ((line) => console.log(line));
  const onError = opts.onError || ((line) => console.error(line));
  const inPage = typeof window !== "undefined" && typeof document !== "undefined";
  const page = opts.onPage || (inPage ? setOnDocument : undefined);
  if (inPage && typeof Worker !== "undefined" && opts.worker !== false) {
    return new Promise((resolve, reject) => {
      const w = new Worker(import.meta.url, { type: "module", name: "milang-run" });
      w.onmessage = (e) => {
        const m = e.data;
        if ("out" in m) onOutput(m.out);
        else if ("page" in m) page(m.page[0], m.page[1]);
        else if ("err" in m) onError(m.err);
        else if ("status" in m) { w.terminate(); resolve({ status: m.status }); }
        else if ("fail" in m) { w.terminate(); reject(new Error(m.fail)); }
      };
      w.onerror = (e) => { w.terminate(); reject(new Error(e.message || "the program's worker failed")); };
      w.postMessage({ args });
    });
  }
  return runHere(args, onOutput, onError, page);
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

function runHere(args, onOutput, onError, onPage) {
  return new Promise((resolve, reject) => {
    let done = false;
    // (in node, emscripten sets process.exitCode as the program exits: the
    // program's exit ends the run, not the node process using it)
    const node = typeof process !== "undefined" && process.versions && process.versions.node;
    const savedExitCode = node ? process.exitCode : undefined;
    // (emscripten sets process.exitCode just after onExit: put back after)
    const finish = (status) => {
      if (done) return;
      done = true;
      if (node) queueMicrotask(() => { process.exitCode = savedExitCode; });
      resolve({ status });
    };
    milangProgram({
      thisProgram: MILANG_PROGRAM, noInitialRun: true,
      print: onOutput, printErr: onError, onExit: finish, onPage,
    }).then((m) => {
      // (the run ends when the program exits, onExit: callMain may return
      // before, as main waits for a task or runs on a thread of its own)
      try {
        m.callMain(args);
      } catch (e) {
        if (e && e.name === "ExitStatus") finish(e.status);
        else if (e !== "unwind") reject(plainError(e));
      }
    }, (e) => reject(plainError(e)));
  });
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
  self.onmessage = (e) => {
    runHere(e.data.args, (line) => self.postMessage({ out: line }), (line) => self.postMessage({ err: line }),
            (id, html) => self.postMessage({ page: [id, html] }))
      .then((r) => self.postMessage({ status: r.status }), (err) => self.postMessage({ fail: String(err) }));
  };
}
