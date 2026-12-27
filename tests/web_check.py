#!/usr/bin/env python3
"""--target web checks (needs emcc and node; skipped without them).

- the web world: build.target, compiles, milang.features, and a compile
  error for what the web has not (world.fs, through a local name too);
- a .js runs in node, with its exit status;
- a .mjs's run(): output, arguments, the exit status, called twice, and
  node's own exit code left alone;
- a .html is the page and its module (app.html, app.mjs, app.wasm);
- --threads async: tasks waiting on each other, waiting inside try, and a
  deadlock reported;
- --interpret with --target web is refused;
- world.fetch (from a server of our own, in node: async and workers; a
  compile error without threads, and natively), and world.page.set (an
  Err in node without a page; run()'s handlers);
- world.page.send / recv: values both ways (BigInt, Bool, Maybe, lists,
  records), a kind with no handler; recv needs threads;
- world.page.serve, without threads (the page calls in) and with: an
  exit from step ends the run, an error in step is the run's error;
- import' brings page scripts (page = ..., NAME.page.js) and JS
  libraries (js = ..., NAME.js).

The test programs themselves run on the web with
    python tests/run.py -m ./milang --mode native --run-arg=--target=web [--run-arg=--threads=async]
"""
import argparse, http.server, json, os, shutil, subprocess, sys, tempfile, threading

ap = argparse.ArgumentParser()
ap.add_argument('-m', '--milang', default='./milang')
args = ap.parse_args()
milang = os.path.abspath(args.milang)

if not (shutil.which('emcc') and shutil.which('node')):
    print('web: skipped (emcc and node are needed)')
    sys.exit(0)

failures = []

def check(name, cond, detail=''):
    if not cond:
        failures.append(name + (': ' + detail if detail else ''))

def run(*cmd, cwd):
    p = subprocess.run(list(cmd), cwd=cwd, capture_output=True, text=True, timeout=600)
    return p.returncode, p.stdout, p.stderr

WORLD = '''{startsWith} = import "std/string"
readIt world path = if (compiles #(world.fs.read.file)) (world.fs.read.file path) (Err (msg = "no files"))
main world =
  world.io.println (build.target + " " + build.os + " " + build.arch)
  world.io.println world.argv
  world.io.println (readIt world "/etc/hostname")
  world.io.println (compiles #(world.process.exit), compiles #(world.process.run), compiles #(world.io.readLine))
  world.io.println (len (filter (\\f -> startsWith f "world.fs") milang.features))
  world.process.exit 3
'''

BAD = '''main world =
  pr = world.process
  world.io.println (world.fs.read.file "x")
  pr.run (cmd = "ls")
'''

ASYNC = '''worker c w =
  _ = w.time.sleep 0.01
  w.task.send c 42
attempt w =
  u = w.task.spawn (\\w2 -> 7)
  n = w.task.await u
  if (n == 7) (error "gave up") n
main world =
  c = world.task.channel 0
  t = world.task.spawn (worker c)
  world.io.println (world.task.recv c)
  _ = world.task.await t
  world.io.println (world.task.try attempt)
'''

DEADLOCK = '''main world =
  c = world.task.channel 0
  world.io.println (world.task.recv c)
'''

RUNNER = '''import { run } from "./app.mjs";
const out = [];
const a = await run({ args: ["x", "two words"], onOutput: (l) => out.push(l), onError: (l) => out.push("E " + l) });
const b = await run({ args: [], onOutput: () => {} });
console.log(JSON.stringify({ a: a.status, b: b.status, out, exitCode: process.exitCode ?? null }));
'''

class Server(http.server.BaseHTTPRequestHandler):
    def log_message(self, *a): pass
    def answer(self, code, body, ctype='text/plain'):
        self.send_response(code)
        self.send_header('Content-Type', ctype)
        self.send_header('Content-Length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)
    def do_GET(self):
        if self.path == '/data.json': self.answer(200, b'{"n": 1}', 'application/json')
        else: self.answer(404, b'no')
    def do_POST(self):
        body = self.rfile.read(int(self.headers.get('Content-Length', 0)))
        self.answer(201, self.headers.get('X-Test', '-').encode() + b' ' + body)

server = http.server.ThreadingHTTPServer(('127.0.0.1', 0), Server)
threading.Thread(target=server.serve_forever, daemon=True).start()
base = 'http://127.0.0.1:%d/' % server.server_address[1]

FETCH = '''{drop} = import "std/list"
find p xs = xs -> [] = Nothing; [x, ...rest] = if (p x) (Just x) (find p rest)
show r = r ->
  Ok {value} =
    ct = default (name = ""; value = "?") (find (\\h -> h.name == "content-type") value.headers)
    toString value.status + " " + ct.value + " " + value.body
  Err {msg} = "Err"
main world =
  base = default "" (head (drop 1 world.argv))
  later = world.task.spawn (\\w -> w.fetch (url = base + "data.json"))
  world.io.println (show (world.fetch (url = base + "data.json")))
  world.io.println (show (world.fetch (url = base + "nothing")))
  world.io.println (show (world.fetch (url = base + "post"; method = "POST"; headers = [(name = "X-Test"; value = "yes")]; body = "payload")))
  world.io.println (show (world.fetch (url = "http://127.0.0.1:9/")))
  world.io.println (show (world.task.await later))
'''
FETCH_OUT = '200 application/json {"n": 1}\n404 text/plain no\n201 text/plain yes payload\nErr\n200 application/json {"n": 1}\n'

PAGE = '''main world =
  r = world.page.set (id = "x"; html = "<b>hi</b>")
  world.io.println (r -> Ok = "set"; Err {msg} = msg)
'''

VALUES = '''main world =
  _ = world.page.send (kind = "show"; data = (n = 1; big = 9007199254740993; f = 1.5; s = "h\\"i\\n"; b = True; l = [1, 2]; m = Just 3; none = Nothing))
  world.io.println (world.page.send (kind = "nobody"; data = 0))
  world.io.println (world.page.recv 5)
'''

VALUES_RUNNER = '''import { run } from "./values.mjs";
const r = run({ handlers: { show: (d) => {
  console.log("got", JSON.stringify(d, (k, v) => typeof v === "bigint" ? v + "n" : v));
  r.post("back", { x: 1, y: 2.5, big: 2n ** 60n, t: true, u: null, list: ["a", { $tag: "Just", val: 4 }] });
} }, onOutput: (l) => console.log("out", l) });
await r;
'''

# (state: the sum so far; "stop" exits with it, "bad" is an error)
SERVE = '''step world n msg = msg.kind ->
  "add" =
    m = n + msg.data
    _ = world.io.println m
    m
  "stop" = world.process.exit n
  _ = error (msg.data + " went wrong")
main world = world.page.serve (state = 0; step = step)
'''

SERVE_RUNNER = '''import { run } from "./serve.mjs";
const out = (l) => console.log("out", l);
const a = run({ onOutput: out });
a.post("add", 1); a.post("add", 2);
setTimeout(() => a.post("add", 4), 50);
setTimeout(() => a.post("stop", null), 100);
console.log("status", (await a).status);
const errs = [];
const b = run({ onOutput: out, onError: (l) => errs.push(l) });
b.post("add", 5);
setTimeout(() => b.post("bad", "x"), 50);
const s = (await b).status;
console.log("error status " + s + ": " + errs.join("|"));
'''

PKG_H = '// (no C)\n'
PKG_PAGE = 'milang.on("auto", () => "from-auto-page-script");\n'
PKG_NAMED = 'milang.on("named", () => "from-named-page-script");\n'
PKG_JS = 'addToLibrary({ js_answer: () => 42 });\n'
PKG_LIB_H = 'int js_answer(void);\nint js_times(int x);\n'
PKG_LIB2 = 'addToLibrary({ js_times: (x) => x * 1000 });\n'
PKG = '''_a = import' "pkg/thing.h" (page = "pkg/named.page.js")
lib = import' "pkg/lib.h" (js = "pkg/more.js")
main world =
  world.io.println (lib.js_answer 0)
  world.io.println (lib.js_times 1)
'''

PAGE_RUNNER = '''import { run } from "./page.mjs";
const pages = [], out = [];
await run({ handlers: { set: (d) => pages.push([d.id, d.html]) }, onOutput: (l) => out.push(l) });
console.log(JSON.stringify({ pages, out }));
'''

with tempfile.TemporaryDirectory() as tmp:
    def write(name, text):
        with open(os.path.join(tmp, name), 'w') as f:
            f.write(text)
    write('app.mi', WORLD)
    write('bad.mi', BAD)
    write('tasks.mi', ASYNC)
    write('dead.mi', DEADLOCK)
    write('runner.mjs', RUNNER)
    write('fetch.mi', FETCH)
    write('page.mi', PAGE)
    write('page-runner.mjs', PAGE_RUNNER)
    write('values.mi', VALUES)
    write('values-runner.mjs', VALUES_RUNNER)
    write('serve.mi', SERVE)
    write('serve-runner.mjs', SERVE_RUNNER)
    os.mkdir(os.path.join(tmp, 'pkg'))
    write('pkg/thing.h', PKG_H)
    write('pkg/thing.page.js', PKG_PAGE)
    write('pkg/named.page.js', PKG_NAMED)
    write('pkg/lib.h', PKG_LIB_H)
    write('pkg/lib.js', PKG_JS)
    write('pkg/more.js', PKG_LIB2)
    write('pkg.mi', PKG)

    # the web world, run in node
    rc, out, err = run(milang, 'run', '--target', 'web', 'app.mi', '--', 'a', cwd=tmp)
    lines = out.splitlines()
    check('run --target web: exit status', rc == 3, f'{rc}: {err}')
    check('build record', lines[:1] == ['web web wasm32'], out)
    check('argv', lines[1:2] == ['[app.mi, a]'], out)
    check('compiles leaves out world.fs', lines[2:3] == ['Err (msg = no files)'], out)
    check('the web world', lines[3:4] == ['(True, False, False)'], out)
    check('milang.features has no world.fs', lines[4:5] == ['0'], out)

    # what the web has not: a compile error, through a local name too
    rc, out, err = run(milang, 'run', '--target', 'web', 'bad.mi', cwd=tmp)
    check('world.fs refused', rc != 0 and 'world.fs.read.file' in err and 'not available on the web target' in err, err)
    check('world.process.run refused (pr = world.process)', 'world.process.run' in err, err)
    rc, out, err = run(milang, 'run', 'bad.mi', cwd=tmp)
    check('natively it compiles', 'not available' not in err, err)

    # a module
    rc, out, err = run(milang, 'compile', '--target', 'web', 'app.mi', '-o', 'app.mjs', cwd=tmp)
    check('compile .mjs', rc == 0, err)
    rc, out, err = run('node', 'runner.mjs', cwd=tmp)
    check('node runs the module, its own exit code untouched', rc == 0, err)
    try:
        r = json.loads(out.strip().splitlines()[-1])
    except Exception:
        r = {}
    check('run(): status', r.get('a') == 3 and r.get('b') == 3, out)
    check('run(): output and args', r.get('out', [])[:2] == ['web web wasm32', '[app.mi, x, two words]'], out)
    check('run(): process.exitCode left alone', r.get('exitCode') is None, out)

    # a page
    os.mkdir(os.path.join(tmp, 'page'))
    rc, out, err = run(milang, 'compile', '--target', 'web', 'app.mi', '-o', 'page/app.html', cwd=tmp)
    check('compile .html', rc == 0, err)
    for f in ('app.html', 'app.mjs', 'app.wasm'):
        check('page: ' + f, os.path.exists(os.path.join(tmp, 'page', f)))
    html = open(os.path.join(tmp, 'page', 'app.html')).read() if os.path.exists(os.path.join(tmp, 'page', 'app.html')) else ''
    check('page imports its module', './app.mjs' in html and 'getAll("arg")' in html)

    rc, out, err = run(milang, 'compile', '--target', 'web', 'app.mi', '-o', 'app.exe', cwd=tmp)
    check('-o names a .js, .mjs, .html or .c', rc != 0 and '.mjs' in err, err)
    rc, out, err = run(milang, 'run', '--interpret', '--target', 'web', 'app.mi', cwd=tmp)
    check('--interpret --target web refused', rc != 0, err)

    # tasks taking turns
    rc, out, err = run(milang, 'run', '--target', 'web', '--threads', 'async', 'tasks.mi', cwd=tmp)
    check('async: tasks, and waiting inside try', rc == 0 and out == 'Just (val = 42)\nErr (msg = gave up)\n', out + err)
    rc, out, err = run(milang, 'run', '--target', 'web', '--threads', 'async', 'dead.mi', cwd=tmp)
    check('async: a deadlock is reported', rc != 0 and 'deadlock' in err, err)
    rc, out, err = run(milang, 'run', '--target', 'web', 'dead.mi', cwd=tmp)
    check('none: waiting needs threads', rc != 0 and 'without threads' in err, err)

    # fetch: the task waits (the others go on); without threads, nothing can
    for th in ('async', 'workers'):
        rc, out, err = run(milang, 'run', '--target', 'web', '--threads', th, 'fetch.mi', '--', base, cwd=tmp)
        check('fetch (--threads %s)' % th, rc == 0 and out == FETCH_OUT, out + err)
    rc, out, err = run(milang, 'run', '--target', 'web', 'fetch.mi', cwd=tmp)
    check('fetch needs threads', rc != 0 and 'world.fetch is not available' in err and '--threads async' in err, err)
    rc, out, err = run(milang, 'run', 'fetch.mi', cwd=tmp)
    check('fetch is not native', rc != 0 and 'not available on the native target' in err, err)

    # the page: none in node, unless run() is given onPage
    rc, out, err = run(milang, 'run', '--target', 'web', 'page.mi', cwd=tmp)
    check('page.set in node: no page', rc == 0 and 'there is no page' in out, out + err)
    rc, out, err = run(milang, 'compile', '--target', 'web', 'page.mi', '-o', 'page.mjs', cwd=tmp)
    check('compile page.mjs', rc == 0, err)
    rc, out, err = run('node', 'page-runner.mjs', cwd=tmp)
    try:
        r = json.loads(out.strip().splitlines()[-1])
    except Exception:
        r = {}
    check('run(): handlers.set', r == {'pages': [['x', '<b>hi</b>']], 'out': ['set']}, out + err)

    # values to the page and back
    rc, out, err = run(milang, 'compile', '--target', 'web', '--threads', 'async', 'values.mi', '-o', 'values.mjs', cwd=tmp)
    check('compile values.mjs', rc == 0, err)
    rc, out, err = run('node', 'values-runner.mjs', cwd=tmp)
    check('values to JS', 'got {"n":1,"big":"9007199254740993n","f":1.5,"s":"h\\"i\\n","b":true,"l":[1,2],"m":{"$tag":"Just","val":3},"none":{"$tag":"Nothing"}}' in out, out + err)
    check('values from JS', 'out Just (val = (kind = back; data = (x = 1; y = 2.5; big = 1152921504606846976; t = True; u = Nothing; list = [a, Just (val = 4)])))' in out, out + err)
    check('a kind with no handler', 'out Err (msg = page.send: the page has no handler for "nobody")' in out, out + err)
    rc, out, err = run(milang, 'run', '--target', 'web', 'values.mi', cwd=tmp)
    check('recv needs threads', rc != 0 and 'world.page.recv is not available' in err, err)

    # serving the page: without threads, and with
    for th in ('none', 'async', 'workers'):
        rc, out, err = run(milang, 'compile', '--target', 'web', '--threads', th, 'serve.mi', '-o', 'serve.mjs', cwd=tmp)
        check('compile serve.mjs (%s)' % th, rc == 0, err)
        rc, out, err = run('node', 'serve-runner.mjs', cwd=tmp)
        check('serve (%s)' % th, out == 'out 1\nout 3\nout 7\nstatus 7\nout 5\nerror status 1: x went wrong\n', out + err)

    # page scripts and JS libraries come with imports
    rc, out, err = run(milang, 'compile', '--target', 'web', 'pkg.mi', '-o', 'pkg.mjs', cwd=tmp)
    check('compile pkg.mjs', rc == 0, err)
    mjs = open(os.path.join(tmp, 'pkg.mjs')).read() if rc == 0 else ''
    check('NAME.page.js comes with the header', 'from-auto-page-script' in mjs)
    check('page = ... comes with the import', 'from-named-page-script' in mjs)
    rc, out, err = run('node', 'pkg.mjs', cwd=tmp)
    rc, out, err = run(milang, 'run', '--target', 'web', 'pkg.mi', cwd=tmp)
    check('NAME.js and js = ...: JS libraries', out == '42\n1000\n', out + err)

server.shutdown()
for f in failures:
    print('FAIL: ' + f)
print('web: %d failure(s)' % len(failures))
sys.exit(1 if failures else 0)
