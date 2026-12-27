// milang (--target web, a .js for node): the program's argv[0] is the
// source file `milang run` names, as for a native program
if (typeof process !== "undefined" && process.env && process.env.MILANG_ARGV0) {
  Module["thisProgram"] = process.env.MILANG_ARGV0;
}

// (an error that ends the program, said plainly: not the engine's trace of
// the generated code; a recursion too deep for the engine's call stack, the
// web's limit on it, as a stack overflow)
if (typeof process !== "undefined" && process.on && typeof __milangOverflow === "undefined") {
  globalThis.__milangOverflow = true;
  process.on("uncaughtException", (e) => {
    const msg = String((e && e.message) || e);
    if (/call stack size exceeded|stack overflow/i.test(msg))
      console.error("stack overflow: the recursion is too deep (on the web, the engine's call stack is the limit)");
    else console.error("error: " + msg);
    process.exit(1);
  });
}
