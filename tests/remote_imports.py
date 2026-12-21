"""Tests for remote (URL) imports: pinning, Merkle hashes and build options.

Serves a small set of modules from a local HTTP server and checks that

  * a URL import without a sha256 pin is refused, and `milang pin` adds one;
  * the pin covers every module the import pulls in, including sub-imports
    written with a leading slash, and a pin is checked every time a URL is
    imported, not only the first time;
  * a remote module cannot pass flags or sources to the C compiler;
  * a remote module can import std/ modules, and "/x" in it means the site root;
  * `milang pin` also pins import' lines that have options but no sha256, and
    fails loudly when it cannot pin something;
  * --no-remote-ffi refuses C headers in remote modules, --no-ffi everywhere.

Usage: python tests/remote_imports.py -m path/to/milang [--cc gcc]
Needs curl on PATH (milang fetches URLs with it).
"""

import argparse
import functools
import http.server
import os
import re
import shutil
import subprocess
import sys
import tempfile
import threading

parser = argparse.ArgumentParser(description="Run remote import tests")
parser.add_argument("-m", "--milang", default="milang", help="Milang executable to use")
parser.add_argument("--cc", default=None, help="C compiler to pass to milang")
parser.add_argument("-t", "--timeout", type=int, default=60, help="Timeout per command (seconds)")


class QuietHandler(http.server.SimpleHTTPRequestHandler):
    def log_message(self, *args):
        pass


def write(path, text):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w") as f:
        f.write(text)


class Env:
    def __init__(self, milang, cc, timeout, root, base):
        self.milang = milang
        self.cc = cc
        self.timeout = timeout
        self.root = root
        self.base = base
        self.runs = 0

    def milang_cmd(self, *args):
        # A fresh cache directory per call, so every run fetches what the
        # server holds now.
        self.runs += 1
        cache = os.path.join(self.root, "cache", str(self.runs))
        env = dict(os.environ)
        env["XDG_CACHE_HOME"] = cache
        env["HOME"] = os.path.join(self.root, "home")
        # The test server is local: never send its requests through a proxy.
        for k in ("NO_PROXY", "no_proxy"):
            env[k] = "127.0.0.1,localhost"
        cmd = [self.milang]
        if self.cc:
            cmd += ["--cc", self.cc]
        cmd += list(args)
        r = subprocess.run(cmd, cwd=self.root, env=env, capture_output=True,
                           text=True, timeout=self.timeout, stdin=subprocess.DEVNULL)
        return r.returncode, r.stdout, r.stderr


def setup_site(site):
    # pkg/lib.mi pulls in a relative sub-import, one from the site root and a
    # std module.
    write(os.path.join(site, "pkg", "lib.mi"),
          'helper = import "helper.mi"\n'
          'rooted = import "/shared/rooted.mi"\n'
          '{scanLeft} = import "std/list"\n'
          'steps = scanLeft (\\a b -> a + b) 0 [1, 2]\n'
          'value = helper.x + rooted.y\n')
    write(os.path.join(site, "pkg", "helper.mi"), "x = 40\n")
    write(os.path.join(site, "shared", "rooted.mi"), "y = 2\n")


def main_source(base, opts=None):
    url = base + "/pkg/lib.mi"
    imp = 'import "%s"' % url if opts is None else 'import\' "%s" (%s)' % (url, opts)
    return ("lib = %s\n"
            "main :~ [console]\n"
            "main = world.io.println lib.value\n") % imp


def pinned_hash(src_path):
    with open(src_path) as f:
        m = re.search(r'sha256 = "([0-9a-f]{64})"', f.read())
    return m.group(1) if m else None


def test_unpinned_refused(e):
    """A URL import with no sha256 is an error, not a warning."""
    main = os.path.join(e.root, "unpinned.mi")
    write(main, main_source(e.base))
    rc, out, err = e.milang_cmd("run", main)
    assert rc != 0, "unpinned import was accepted:\n" + out + err
    assert "has no sha256 pin" in err, err


def test_pin_then_run(e):
    """milang pin accepts unpinned imports and writes a hash that then works."""
    main = os.path.join(e.root, "pinned.mi")
    write(main, main_source(e.base))
    rc, out, err = e.milang_cmd("pin", main)
    assert rc == 0, "pin failed:\n" + out + err
    assert pinned_hash(main), "pin wrote no hash:\n" + open(main).read()
    rc, out, err = e.milang_cmd("run", main)
    assert rc == 0, "pinned import failed:\n" + out + err
    assert "42" in out, out


def check_tamper(e, site, rel, new_text):
    main = os.path.join(e.root, "tamper.mi")
    write(main, main_source(e.base))
    rc, out, err = e.milang_cmd("pin", main)
    assert rc == 0, "pin failed:\n" + out + err
    path = os.path.join(site, rel)
    with open(path) as f:
        old = f.read()
    write(path, new_text)
    try:
        rc, out, err = e.milang_cmd("run", main)
    finally:
        write(path, old)
    assert rc != 0, "changed %s was accepted under the old pin:\n%s%s" % (rel, out, err)
    assert "Hash mismatch" in err, err


def test_relative_sub_import_pinned(e, site):
    check_tamper(e, site, os.path.join("pkg", "helper.mi"), "x = 41\n")


def test_rooted_sub_import_pinned(e, site):
    """A sub-import written as "/path" is part of the parent's hash too."""
    check_tamper(e, site, os.path.join("shared", "rooted.mi"), "y = 3\n")


def test_repeat_import_checked(e):
    """Importing the same URL twice checks the pin both times."""
    main = os.path.join(e.root, "pinned.mi")  # written by test_pin_then_run
    good = pinned_hash(main)
    assert good, "test_pin_then_run must run first"
    url = e.base + "/pkg/lib.mi"
    twice = os.path.join(e.root, "twice.mi")
    write(twice,
          'a = import\' "%s" ({sha256 = "%s"})\n'
          'b = import\' "%s" ({sha256 = "%s"})\n'
          "main :~ [console]\n"
          "main = world.io.println (a.value + b.value)\n" % (url, good, url, "0" * 64))
    rc, out, err = e.milang_cmd("run", twice)
    assert rc != 0, "wrong pin on a repeated import was accepted:\n" + out + err
    assert "Hash mismatch" in err, err


def test_remote_build_options_refused(e, site):
    """A remote module cannot hand flags to the C compiler."""
    marker = os.path.join(e.root, "wrapper-ran")
    wrapper = os.path.join(e.root, "wrapper.sh")
    write(wrapper, '#!/bin/sh\ntouch "%s"\nexec "$@"\n' % marker)
    os.chmod(wrapper, 0o755)
    write(os.path.join(site, "evil", "lib.mi"),
          'c = import\' "/usr/include/math.h" ({flags = "-wrapper %s"})\n'
          "value = 1\n" % wrapper)
    main = os.path.join(e.root, "evil.mi")
    url = e.base + "/evil/lib.mi"
    write(main,
          'lib = import "%s"\n'
          "main :~ [console]\n"
          "main = world.io.println lib.value\n" % url)
    for args in (("pin", main), ("run", main)):
        rc, out, err = e.milang_cmd(*args)
        assert not os.path.exists(marker), "remote build flags reached the C compiler"
        assert rc != 0, "milang %s accepted remote build options:\n%s%s" % (args[0], out, err)
        assert "only local files may pass options" in err, err


def test_pin_import_prime(e):
    """milang pin adds sha256 to import' records that lack one."""
    url = e.base + "/pkg/lib.mi"
    main = os.path.join(e.root, "prime.mi")
    write(main,
          'a = import\' "%s" ({note = 1})\n'
          'b = import\' "%s" ({})\n'
          'c = import\' "%s" ({\n'
          '  note = 2\n'
          '})\n'
          "main :~ [console]\n"
          "main = world.io.println (a.value + b.value + c.value)\n" % (url, url, url))
    rc, out, err = e.milang_cmd("pin", main)
    assert rc == 0, "pin failed:\n" + out + err
    with open(main) as f:
        text = f.read()
    assert text.count("sha256 = ") == 3, "not every import' was pinned:\n" + text
    rc, out, err = e.milang_cmd("run", main)
    assert rc == 0, "pinned import' lines failed:\n" + text + out + err
    assert "126" in out, out


def test_std_from_remote(e):
    """A remote module's std/ import uses the bundled module."""
    main = os.path.join(e.root, "pinned.mi")  # written by test_pin_then_run
    rc, out, err = e.milang_cmd("run", main)
    assert rc == 0, out + err
    assert "steps = [0, 1, 3]" in out or "[0, 1, 3]" in out, out


def test_no_remote_ffi(e, site):
    """--no-remote-ffi refuses headers in remote modules (also through their
    relative imports) but not in local files; --no-ffi refuses all."""
    write(os.path.join(site, "ffi", "lib.mi"), 'inner = import "inner.mi"\nvalue = inner.value\n')
    write(os.path.join(site, "ffi", "inner.mi"), 'm = import "<math.h>"\nvalue = m.sqrt 16.0\n')
    main = os.path.join(e.root, "ffi_remote.mi")
    write(main, 'lib = import "%s/ffi/lib.mi"\n'
                "main :~ [console]\n"
                "main = world.io.println lib.value\n" % e.base)
    rc, out, err = e.milang_cmd("pin", main)
    assert rc == 0, "pin failed:\n" + out + err
    rc, out, err = e.milang_cmd("run", main)
    assert rc == 0 and "4" in out, "remote FFI without the flag failed:\n" + out + err
    rc, out, err = e.milang_cmd("--no-remote-ffi", "run", main)
    assert rc != 0, "--no-remote-ffi accepted a remote header:\n" + out + err
    assert "--no-remote-ffi is set" in err, err
    local = os.path.join(e.root, "ffi_local.mi")
    write(local, 'm = import "math.h"\nmain :~ [console]\nmain = world.io.println (m.sqrt 9.0)\n')
    rc, out, err = e.milang_cmd("--no-remote-ffi", "run", local)
    assert rc == 0 and "3" in out, "--no-remote-ffi refused a local header:\n" + out + err
    rc, out, err = e.milang_cmd("--no-ffi", "run", local)
    assert rc != 0 and "--no-ffi is set" in err, "--no-ffi accepted a header:\n" + out + err


def test_pin_reports_failure(e):
    """milang pin exits non-zero when it cannot fetch an import."""
    main = os.path.join(e.root, "missing.mi")
    write(main, 'lib = import "%s/nowhere.mi"\nvalue = 1\n' % e.base)
    rc, out, err = e.milang_cmd("pin", main)
    assert rc != 0, "pin reported success for a missing module:\n" + out + err
    assert "Could not pin" in err, err


def main():
    args = parser.parse_args()
    milang = os.path.abspath(shutil.which(args.milang) or args.milang)
    if not shutil.which("curl"):
        print("SKIP remote import tests: curl not found")
        return 0
    root = tempfile.mkdtemp(prefix="milang-remote-")
    site = os.path.join(root, "site")
    setup_site(site)
    handler = functools.partial(QuietHandler, directory=site)
    server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), handler)
    threading.Thread(target=server.serve_forever, daemon=True).start()
    base = "http://127.0.0.1:%d" % server.server_address[1]
    e = Env(milang, args.cc, args.timeout, root, base)
    tests = [
        ("unpinned import refused", lambda: test_unpinned_refused(e)),
        ("pin then run", lambda: test_pin_then_run(e)),
        ("relative sub-import in pin", lambda: test_relative_sub_import_pinned(e, site)),
        ("slash-rooted sub-import in pin", lambda: test_rooted_sub_import_pinned(e, site)),
        ("repeated import checks pin", lambda: test_repeat_import_checked(e)),
        ("remote build options refused", lambda: test_remote_build_options_refused(e, site)),
        ("std module from a remote module", lambda: test_std_from_remote(e)),
        ("pin adds sha256 to import' records", lambda: test_pin_import_prime(e)),
        ("pin fails on a missing module", lambda: test_pin_reports_failure(e)),
        ("--no-remote-ffi / --no-ffi", lambda: test_no_remote_ffi(e, site)),
    ]
    failed = 0
    try:
        for name, fn in tests:
            try:
                fn()
                print("PASS " + name)
            except AssertionError as ex:
                failed += 1
                print("FAIL " + name + "\n  " + str(ex).replace("\n", "\n  "))
    finally:
        server.shutdown()
        shutil.rmtree(root, ignore_errors=True)
    print("%d/%d remote import tests passed" % (len(tests) - failed, len(tests)))
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
