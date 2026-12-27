"""Tests for package imports from git repositories.

Builds a small git repository with tags and checks that

  * a package import without a sha256 pin is refused, and `milang pin` adds one;
  * a tag is found by its end (@1.0 finds v1.0, not v11.0 or 0.1.0), several
    matching tags are an error, and no import's tag means the default branch;
  * a package's module is p/n.mi, p/src/n.mi or p/main.mi, and the packages
    of one repository import each other by relative path;
  * a pin is checked, and changing an import's tag without its pin fails;
  * a pinned package runs from the cache with its repository gone;
  * an import leaving the package's repository is refused;
  * a package may compile its own C sources, and --no-remote-ffi refuses them;
  * milang add picks a package's newest release (its own tags first) and
    pins it; milang update moves imports to the newest tag of their series
    with the same major version (--major to cross it), keeping how the tag
    was written, and --dry-run changes nothing;
  * milang update compiles the project against the new versions and leaves
    an import that breaks it as it was (and updates the others);
  * milang api lists a package's names and compares two versions, with the
    release the change calls for, between tags or since a tag; --uses lists
    what of the compiler a module uses (what it tests for with compiles
    apart), with the oldest release it works with.

Usage: python tests/package_imports.py -m path/to/milang [--cc gcc]
Needs git on PATH.
"""

import argparse
import os
import re
import shutil
import subprocess
import sys
import tempfile

parser = argparse.ArgumentParser(description="Run package import tests")
parser.add_argument("-m", "--milang", default="milang", help="Milang executable to use")
parser.add_argument("--cc", default=None, help="C compiler to pass to milang")
parser.add_argument("-t", "--timeout", type=int, default=120, help="Timeout per command (seconds)")


def write(path, text):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w") as f:
        f.write(text)


def git(repo, *args):
    env = dict(os.environ, GIT_AUTHOR_NAME="t", GIT_AUTHOR_EMAIL="t@t",
               GIT_COMMITTER_NAME="t", GIT_COMMITTER_EMAIL="t@t")
    subprocess.run(["git", "-C", repo] + list(args), check=True, env=env,
                   capture_output=True)


class Env:
    def __init__(self, milang, cc, timeout, root):
        self.milang = milang
        self.cc = cc
        self.timeout = timeout
        self.root = root
        self.repo = os.path.join(root, "repo")
        self.url = "git+file://" + self.repo

    def run(self, *args, cache="shared"):
        env = dict(os.environ)
        env["XDG_CACHE_HOME"] = os.path.join(self.root, "cache", cache)
        env["HOME"] = os.path.join(self.root, "home")
        env["MILANG_NO_BIN_CACHE"] = "1"
        cmd = [self.milang] + (["--cc", self.cc] if self.cc else []) + list(args)
        r = subprocess.run(cmd, cwd=self.root, env=env, capture_output=True, text=True,
                           timeout=self.timeout, stdin=subprocess.DEVNULL)
        return r.returncode, r.stdout, r.stderr

    def program(self, name, imports, body):
        """A main file importing (name, spec) pairs, pinned; returns its path."""
        path = os.path.join(self.root, name)
        write(path, "".join('%s = import "%s"\n' % (n, s) for n, s in imports)
              + "main world =\n" + "".join("  " + l + "\n" for l in body))
        rc, out, err = self.run("pin", path)
        assert rc == 0, "pin failed:\n" + out + err
        return path


def setup_repo(e):
    r = e.repo
    os.makedirs(r)
    git(r, "init", "-q", "-b", "main")
    write(os.path.join(r, "util", "src", "util.mi"), 'shout s = s + "!"\n')
    write(os.path.join(r, "greet", "greet.mi"),
          'u = import "../util/src/util.mi"\nhello n = u.shout ("hello " + n)\n')
    write(os.path.join(r, "main.mi"), "version = 1\n")
    write(os.path.join(r, "tool", "main.mi"), "name = \"tool\"\n")
    write(os.path.join(r, "bad", "bad.mi"), 'x = import "../../outside.mi"\n')
    write(os.path.join(r, "ffi", "c.h"), "int twice(int x);\n")
    write(os.path.join(r, "ffi", "c.c"), "int twice(int x) { return 2 * x; }\n")
    write(os.path.join(r, "ffi", "ffi.mi"), 'c = import "c.h"\ntwice x = c.twice x\n')
    git(r, "add", "-A")
    git(r, "commit", "-qm", "one")
    for t in ("v1.0", "v11.0", "0.1.0"):
        git(r, "tag", t)
    write(os.path.join(r, "util", "src", "util.mi"), 'shout s = s + "!!"\n')
    write(os.path.join(r, "main.mi"), "version = 2\n")
    write(os.path.join(r, "json", "json.mi"), "v = 2\n")
    git(r, "add", "-A")
    git(r, "commit", "-qm", "two")
    for t in ("v2.0", "json-2.0"):
        git(r, "tag", t)


def test_unpinned_refused(e):
    path = os.path.join(e.root, "unpinned.mi")
    write(path, 'g = import "%s//greet@v1.0"\nmain world = world.io.println (g.hello "x")\n' % e.url)
    rc, out, err = e.run("run", path)
    assert rc != 0 and "has no sha256 pin" in err, out + err


def test_tag_suffix_and_layout(e):
    path = e.program("layout.mi",
                     [("g", e.url + "//greet@1.0"), ("u", e.url + "//util@v2.0"),
                      ("root", e.url), ("t", e.url + "//tool@v1.0")],
                     ["world.io.println (g.hello \"you\")", "world.io.println (u.shout \"x\")",
                      "world.io.println (toString root.version)", "world.io.println t.name"])
    rc, out, err = e.run("run", path)
    assert rc == 0, out + err
    # 1.0 is v1.0 (the first commit), the default branch is the second
    assert out.split() == ["hello", "you!", "x!!", "2", "tool"], out


def test_ambiguous_and_missing_tags(e):
    for tag, msg in (("2.0", "matches several tags"), ("9.9", "no tag matches")):
        path = os.path.join(e.root, "tag.mi")
        write(path, 'g = import "%s//greet@%s"\nmain world = world.io.println "x"\n' % (e.url, tag))
        rc, out, err = e.run("pin", path)
        assert rc != 0 and msg in err, "@%s: %s%s" % (tag, out, err)


def test_wrong_pin(e):
    path = e.program("wrong.mi", [("g", e.url + "//greet@v1.0")], ['world.io.println (g.hello "x")'])
    src = open(path).read()
    write(path, re.sub(r'sha256 = "[0-9a-f]{64}"', 'sha256 = "' + "0" * 64 + '"', src))
    rc, out, err = e.run("run", path)
    assert rc != 0 and "Hash mismatch" in err, out + err


def test_changed_tag_old_pin(e):
    path = e.program("retag.mi", [("u", e.url + "//util@v1.0")], ['world.io.println (u.shout "x")'])
    rc, out, err = e.run("run", path)
    assert rc == 0 and "x!" in out, out + err
    write(path, open(path).read().replace("@v1.0", "@v2.0"))
    rc, out, err = e.run("run", path)
    assert rc != 0 and "Hash mismatch" in err, "a changed tag ran under the old pin:\n" + out + err


def test_offline_from_cache(e):
    path = e.program("offline.mi", [("g", e.url + "//greet@v2.0")], ['world.io.println (g.hello "x")'])
    rc, out, err = e.run("run", path, cache="offline")
    assert rc == 0, out + err
    away = e.repo + ".away"
    os.rename(e.repo, away)
    try:
        rc, out, err = e.run("run", path, cache="offline")
    finally:
        os.rename(away, e.repo)
    assert rc == 0 and "hello x!!" in out, "pinned package needed its repository:\n" + out + err


def test_escape_refused(e):
    write(os.path.join(e.root, "outside.mi"), "secret = 1\n")
    path = e.program("escape.mi", [("b", e.url + "//bad@v1.0")], ["world.io.println (toString b.x.secret)"])
    rc, out, err = e.run("run", path)
    assert rc != 0 and "leaves its package's repository" in err, out + err


def test_ffi(e):
    path = e.program("ffi.mi", [("f", e.url + "//ffi@v1.0")], ["world.io.println (toString (f.twice 21))"])
    rc, out, err = e.run("run", path)
    assert rc == 0 and "42" in out, out + err
    rc, out, err = e.run("--no-remote-ffi", "run", path)
    assert rc != 0 and "--no-remote-ffi" in err, out + err


def test_add_update(e):
    proj = os.path.join(e.root, "proj")
    os.makedirs(proj)
    deps = os.path.join(proj, "deps.mi")

    def run(*args):
        rc, out, err = e.run(*args, "--file", deps)
        assert rc == 0, " ".join(args) + ":\n" + out + err
        return out

    run("add", e.url + "//json")             # its own tags: json-2.0
    run("add", e.url + "//greet@v2.0")
    run("add", e.url + "//util@1.0", "--as", "oldutil")
    rc, out, err = e.run("add", e.url + "//greet", "--file", deps)
    assert rc != 0 and "already has greet" in err, out + err
    text = open(deps).read()
    assert "//json@json-2.0\"" in text and "//greet@v2.0\"" in text and "//util@1.0\"" in text, text
    assert text.count("sha256") == 3, text

    # a newer release of each series
    write(os.path.join(e.repo, "json", "json.mi"), "v = 3\n")
    git(e.repo, "commit", "-qam", "three")
    git(e.repo, "tag", "json-2.10")
    git(e.repo, "tag", "v2.1")
    out = run("update", "--dry-run")
    assert "json-2.0 -> json-2.10" in out, out
    assert open(deps).read() == text, "--dry-run changed the file"
    out = run("update", "json", "oldutil")
    # (v11.0 is a new major version: not taken without --major)
    assert "json-2.0 -> json-2.10" in out and "up to date (v1.0); v11.0 is out" in out, out
    text2 = open(deps).read()
    assert "//json@json-2.10\"" in text2 and "//util@1.0\"" in text2, text2
    out = run("update", "--major", "oldutil")
    assert "v1.0 -> v11.0" in out, out
    text2 = open(deps).read()
    assert "//util@11.0\"" in text2, text2
    assert "//greet@v2.0\"" in text2, "update of named imports changed another:\n" + text2
    write(os.path.join(proj, "main.mi"),
          'deps = import "deps.mi"\nmain world = world.io.println (toString deps.json.v)\n')
    rc, out, err = e.run("run", os.path.join(proj, "main.mi"))
    assert rc == 0 and out.strip() == "3", out + err


def setup_lib(e):
    """A package lib with releases lib-1.0 and lib-1.1, which (wrongly, for
    a minor release) renames add to plus."""
    lib = os.path.join(e.repo, "lib", "lib.mi")
    write(lib, 'add a b = a + b\nShape = {Circle r; Square s}\nname = "lib"\n')
    git(e.repo, "add", "-A")
    git(e.repo, "commit", "-qm", "lib 1.0")
    git(e.repo, "tag", "lib-1.0")
    write(lib, 'plus a b = a + b\nShape = {Circle r; Square s}\nname = "lib"\n')
    git(e.repo, "commit", "-qam", "lib 1.1")
    git(e.repo, "tag", "lib-1.1")
    return lib


def test_update_check(e):
    setup_lib(e)
    proj = os.path.join(e.root, "proj2")
    os.makedirs(proj)
    deps = os.path.join(proj, "deps.mi")
    for spec in ("//lib@lib-1.0", "//json@json-2.0"):
        rc, out, err = e.run("add", e.url + spec, "--file", deps)
        assert rc == 0, out + err
    write(os.path.join(proj, "main.mi"),
          'deps = import "deps.mi"\nmain world = world.io.println (toString (deps.lib.add deps.json.v 1))\n')
    before = open(deps).read()
    rc, out, err = e.run("update", "--file", deps)
    assert rc != 0, out + err
    assert "lib-1.0 -> lib-1.1 breaks the build" in err and "the module has no add" in err, out + err
    assert "json-2.0 -> json-2.10" in out, out + err
    text = open(deps).read()
    assert "//lib@lib-1.0\"" in text and "//json@json-2.10\"" in text, text
    assert text.count("sha256") == 2 and text != before, text
    rc, out, err = e.run("run", os.path.join(proj, "main.mi"))
    assert rc == 0 and out.strip() == "4", out + err
    # --no-check takes it anyway
    rc, out, err = e.run("update", "--file", deps, "--no-check", "lib")
    assert rc == 0 and "lib-1.0 -> lib-1.1" in out, out + err


def test_api(e):
    lib = os.path.join(e.repo, "lib", "lib.mi")
    rc, out, err = e.run("api", e.url + "//lib@lib-1.0")
    assert rc == 0, out + err
    assert out.splitlines() == ["add a b", "Shape = {Circle r; Square s}", "name"], out
    rc, out, err = e.run("api", e.url + "//lib@lib-1.0", "@lib-1.1")
    assert rc == 0, out + err
    assert "major add: removed" in out and "minor plus: added" in out, out
    assert "release: major (lib-1.0 -> lib-2.0)" in out, out
    # since a tag, for a file in a git repository: names added, and a
    # constructor added (a major change: matches on Shape must handle it)
    write(lib, 'plus a b = a + b\nminus a b = a - b\nShape = {Circle r; Square s}\nname = "lib"\n')
    rc, out, err = e.run("api", lib, "--since", "last")
    assert rc == 0, out + err
    assert "minor minus: added" in out and "release: minor (lib-1.1 -> lib-1.2)" in out, out
    write(lib, 'plus a b = a + b\nShape = {Circle r; Square s; Dot}\nname = "lib"\n')
    rc, out, err = e.run("api", lib, "--since", "lib-1.1")
    assert rc == 0 and "major Shape: constructor Dot added" in out, out + err
    git(e.repo, "checkout", "-q", "--", "lib/lib.mi")
    rc, out, err = e.run("api", lib, "--since", "lib-1.1")
    assert rc == 0 and "no change to the public names" in out and "release: patch (lib-1.1 -> lib-1.1.1)" in out, out + err


def test_api_uses(e):
    d = os.path.join(e.root, "usesrepo")
    write(os.path.join(d, "u", "u.mi"),
          'h = import "helper.mi"\n'
          '{take} = import "std/list"\n'
          'half n = 2.0 * float n\n'
          'link world p = if (compiles #(world.fs.read.fly)) (world.fs.read.fly p) (h.first (take 1 [p]))\n'
          'main world = world.io.println (toString (half 1))\n')
    write(os.path.join(d, "u", "helper.mi"), 'first xs = default "" (head xs)\n')
    rc, out, err = e.run("api", "--uses", os.path.join(d, "u", "u.mi"))
    assert rc == 0, out + err
    req, opt = out.split("uses when there")
    for name in ("float", "head", "default", "std/list.take", "world.io.println"):
        assert "  " + name + "\n" in req, name + " not in the uses:\n" + out
    assert "world.fs.read.fly" in opt and "world.fs.read.fly" not in req, out
    assert "needs: " in out, out
    # a module's own ffi (a C import) is not the compiler's ffi
    write(os.path.join(d, "u", "c.mi"),
          'ffi = import\' "c_ffi.h" (src = "c_ffi.c")\n'
          'twice n = ffi.c_twice n\n')
    write(os.path.join(d, "u", "c_ffi.h"), 'long c_twice(long n);\n')
    write(os.path.join(d, "u", "c_ffi.c"), 'long c_twice(long n) { return 2 * n; }\n')
    rc, out, err = e.run("api", "--uses", os.path.join(d, "u", "c.mi"))
    assert rc == 0 and "ffi.c_twice" not in out and "no milang has" not in out, out + err
    # a local name for a part of the world: pr = world.process
    write(os.path.join(d, "u", "w.mi"),
          'start world =\n  pr = world.process\n  pr.spawn (cmd = "cat")\n')
    rc, out, err = e.run("api", "--uses", os.path.join(d, "u", "w.mi"))
    assert rc == 0 and "  world.process.spawn\n" in out, out + err
    rc, out, err = e.run("api", "--features", "--since", "0.1.0")
    assert rc == 0 and "features since 0.1.0:" in out and "\nrelease: " in out, out + err
    rc, out, err = e.run("api", "--features")
    assert rc == 0 and "world.fs.read.link\n" in out and "std/list.take\n" in out, out[:500] + err


def test_reduce_own(e):
    path = os.path.join(e.root, "own", "own.mi")
    write(path, 'square x = x * x\n'
                'answer = square 6 + square 2\n'
                'evens = filter (\\x -> x % 2 == 0) (range 0 7)\n'
                'main world = world.io.println answer\n')
    rc, out, err = e.run("reduce", "--own", path)
    assert rc == 0, out + err
    names = re.findall(r"^  (\w+) =", out, re.M)
    assert names == ["square", "answer", "evens", "main"], out
    assert "answer = 40" in out, out
    assert "evens = [0, 2, 4, 6]" in out, out
    rc, out, err = e.run("reduce", path)
    assert rc == 0 and "toString" in out, "without --own, the prelude is shown too"


def main():
    args = parser.parse_args()
    milang = os.path.abspath(args.milang) if os.path.sep in args.milang else args.milang
    if shutil.which("git") is None:
        print("SKIP package import tests: git not found")
        return 0
    root = tempfile.mkdtemp(prefix="milang-pkg-")
    e = Env(milang, args.cc, args.timeout, root)
    setup_repo(e)
    tests = [
        ("unpinned package refused", test_unpinned_refused),
        ("tag suffixes and package layout", test_tag_suffix_and_layout),
        ("ambiguous and missing tags", test_ambiguous_and_missing_tags),
        ("wrong pin", test_wrong_pin),
        ("changed tag with the old pin", test_changed_tag_old_pin),
        ("offline from the cache", test_offline_from_cache),
        ("import leaving the repository", test_escape_refused),
        ("package C sources and --no-remote-ffi", test_ffi),
        ("milang add and milang update", test_add_update),
        ("milang update compiles the project", test_update_check),
        ("milang api", test_api),
        ("milang api --uses", test_api_uses),
        ("milang reduce --own", test_reduce_own),
    ]
    failed = 0
    try:
        for name, fn in tests:
            try:
                fn(e)
                print("PASS " + name)
            except AssertionError as ex:
                failed += 1
                print("FAIL " + name + "\n  " + str(ex).replace("\n", "\n  "))
    finally:
        shutil.rmtree(root, ignore_errors=True)
    print("%d/%d package import tests passed" % (len(tests) - failed, len(tests)))
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
