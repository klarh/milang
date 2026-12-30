"""Milang test runner.

For each tests/NAME.mi:
  * if NAME.mi.errors exists, every non-comment line in it must appear in
    stderr (the program is expected to fail);
  * otherwise the program must exit 0, and if NAME.expected exists its
    stdout must match that file exactly;
  * if NAME.mi.warnings exists, every non-comment line in it must appear in
    stderr as well.

A test whose output is the platform's own (the OS's name, say) keeps it in
NAME.expected.PLATFORM (PLATFORM as Python's sys.platform: linux, darwin,
win32), which on that platform is used in place of NAME.expected.

Each test runs under the native backend, the interpreter, or both
(--mode).  In "both" mode the two backends must also print the same stdout.

--docs DIR additionally runs every ```milang,run block in the Markdown
files under DIR and requires it to exit 0, and compiles every
```milang,error block and requires it to be refused by the compiler, with
the text of each of its `-- error: TEXT` comments in the message.

--update rewrites NAME.expected from the native backend's stdout for every
passing test that is not an error test (review the diff before committing).
"""

import argparse
import collections
import multiprocessing
import json
import os
import re
import subprocess
import sys
import tempfile

parser = argparse.ArgumentParser(description="Run tests")
parser.add_argument(
    "-n", "--n-workers", type=int, help="Number of tests to run in parallel"
)
parser.add_argument("-m", "--milang", default="milang", help="Milang executable to use")
parser.add_argument(
    "-t", "--timeout", type=int, default=30, help="Timeout for each test (seconds)"
)
parser.add_argument(
    "-d", "--test-dir", default=os.path.dirname(os.path.abspath(__file__)),
    help="Directory for tests",
)
parser.add_argument(
    "--cc", default=None, help="C compiler to pass to milang (e.g. gcc, clang)"
)
parser.add_argument(
    "--mode", choices=["native", "interpret", "both"], default="both",
    help="Which backend(s) to run each test with",
)
parser.add_argument(
    "--docs", default=None, metavar="DIR",
    help="Also run ```milang,run examples from Markdown files under DIR",
)
parser.add_argument(
    "--update", action="store_true",
    help="Write NAME.expected from native stdout for passing tests",
)
parser.add_argument(
    "-k", "--filter", default=None, help="Only run tests whose name contains this"
)
parser.add_argument(
    "--exclude", action="append", default=[],
    help="Skip tests whose name contains this (may be repeated)",
)

parser.add_argument(
    "--run-arg", action="append", default=[], dest="run_args",
    help="An option for milang run (may be repeated): --run-arg=--target=web",
)

# (milang run's extra options, from --run-arg: through the environment,
# which the pool's worker processes inherit, as they do not this module's
# globals when they are started afresh)
def run_args():
    return json.loads(os.environ.get("MILANG_TEST_RUN_ARGS", "[]"))

FENCE_RE = re.compile(r"```milang,(run|error)\s*\n(.*?)```", re.DOTALL)
ERROR_NOTE_RE = re.compile(r"--\s*error:\s*(.*\S)")


def invoke(milang, cc, mode, filename, timeout):
    cmd = [milang]
    if cc:
        cmd += ["--cc", cc]
    cmd += ["run"] + run_args()
    if mode == "interpret":
        cmd += ["--interpret"]
    cmd += [filename]
    try:
        # stdin is empty, so programs that read it see end-of-input
        # (UTF-8 whatever the locale; a byte that is not UTF-8 shows as \xNN
        # rather than stopping the run)
        r = subprocess.run(cmd, timeout=timeout, capture_output=True, text=True,
                           encoding="utf-8", errors="backslashreplace",
                           stdin=subprocess.DEVNULL, env=test_env(filename))
        return r.returncode, r.stdout, r.stderr
    except subprocess.TimeoutExpired:
        return None, "", ""


def test_env(filename):
    """The environment for a test: NAME.mi.env's KEY=VALUE lines (blank lines
    and # comments aside) over this one's, e.g. a small compile-time budget
    for a test of what happens when it runs out."""
    env = dict(os.environ)
    path = filename + ".env"
    if os.path.exists(path):
        with open(path, encoding="utf-8") as f:
            for line in f:
                line = line.strip()
                if line and not line.startswith("#") and "=" in line:
                    k, v = line.split("=", 1)
                    env[k.strip()] = v.strip()
    return env


def expected_path(filename):
    """NAME.expected, or NAME.expected.PLATFORM where there is one."""
    base = os.path.splitext(filename)[0] + ".expected"
    own = base + "." + sys.platform
    if os.path.exists(own):
        return own
    # (NAME.expected.web, for --run-arg=--target=web)
    target = [a.split("=", 1)[1] for a in run_args() if a.startswith("--target=")]
    if target and os.path.exists(base + "." + target[-1]):
        return base + "." + target[-1]
    return base


def check_one(label, filename, milang, cc, mode, timeout, compare=True):
    """Run one program in one mode; return (ok, reason, stdout, stderr)."""
    code, out, err = invoke(milang, cc, mode, filename, timeout)
    if code is None:
        return False, "timeout", out, err
    # (a program using what the target has not, world.fs on the web, is
    # skipped there: it runs natively)
    if code != 0 and re.search(r"(is|are) not available on the \w+ target", err):
        return None, "skipped", out, err
    # (likewise one that needs threads, built without them: --threads none)
    threads = [a for a in run_args() if a.startswith("--threads=")]
    if code != 0 and "without threads nothing else can" in err and threads[-1:] in ([], ["--threads=none"]):
        return None, "skipped", out, err

    error_file = filename + ".errors"
    if os.path.exists(error_file):
        with open(error_file, encoding="utf-8") as f:
            wanted = [l.strip() for l in f if l.strip() and not l.startswith("#")]
        missing = [w for w in wanted if w not in err]
        if missing:
            return False, "missing expected error: {!r}".format(missing[0]), out, err
        return True, "", out, err

    if code != 0:
        return False, "exit code {}".format(code), out, err

    warning_file = filename + ".warnings"
    if os.path.exists(warning_file):
        with open(warning_file, encoding="utf-8") as f:
            wanted = [l.strip() for l in f if l.strip() and not l.startswith("#")]
        missing = [w for w in wanted if w not in err]
        if missing:
            return False, "missing expected warning: {!r}".format(missing[0]), out, err

    expected_file = expected_path(filename)
    if compare and os.path.exists(expected_file):
        with open(expected_file, encoding="utf-8") as f:
            expected = f.read()
        if out != expected:
            return False, "stdout differs from {}".format(
                os.path.basename(expected_file)), out, err
    return True, "", out, err


def run_test(name, filename, milang, cc, modes, timeout, compare=True):
    results = {}
    for mode in modes:
        results[mode] = check_one(name, filename, milang, cc, mode, timeout, compare)

    failures = []
    skipped = any(ok is None for ok, _, _, _ in results.values())
    for mode, (ok, reason, out, err) in results.items():
        if ok is False:
            failures.append((mode, reason, out, err))

    # Backends must agree on stdout for successful, non-error tests.
    if not failures and not skipped and len(modes) == 2 and not os.path.exists(filename + ".errors"):
        n_out, i_out = results["native"][2], results["interpret"][2]
        if n_out != i_out:
            failures.append(("both", "native and interpreter stdout differ",
                             n_out, i_out))

    return dict(name=name, filename=filename, failures=failures, skipped=skipped,
                native_out=results.get("native", (None, None, None, None))[2])


def collect_doc_examples(doc_dir, tmp_dir):
    examples = []
    for root, _dirs, files in os.walk(doc_dir):
        for fn in sorted(files):
            if not fn.endswith(".md"):
                continue
            path = os.path.join(root, fn)
            with open(path, encoding="utf-8") as f:
                content = f.read()
            for i, m in enumerate(FENCE_RE.finditer(content)):
                line = content.count("\n", 0, m.start()) + 1
                rel = os.path.relpath(path, doc_dir)
                src = os.path.join(tmp_dir, "{}_{}.mi".format(
                    rel.replace(os.sep, "_").replace(".md", ""), i))
                with open(src, "w", encoding="utf-8") as f:
                    f.write(m.group(2))
                if m.group(1) == "error":
                    # (refused when compiling: the compiler's count of
                    # errors, and what the block's comments say)
                    with open(src + ".errors", "w", encoding="utf-8") as f:
                        f.write("error(s)\n")
                        for note in ERROR_NOTE_RE.findall(m.group(2)):
                            f.write(note + "\n")
                examples.append(("docs/{}:{}".format(rel, line), src))
    return sorted(examples)


def main(n_workers, milang, timeout, test_dir, cc, mode, docs, update, filter, exclude, run_args=()):
    os.environ["MILANG_TEST_RUN_ARGS"] = json.dumps(list(run_args))
    milang = os.path.abspath(milang)
    modes = ["native", "interpret"] if mode == "both" else [mode]
    if update and "native" not in modes:
        modes = ["native"] + modes

    tests = []
    for item in sorted(os.listdir(test_dir)):
        if (item.endswith(".mi") and (not filter or filter in item)
                and not any(x in item for x in exclude)):
            tests.append((item, os.path.join(test_dir, item)))

    with tempfile.TemporaryDirectory() as tmp_dir:
        doc_examples = collect_doc_examples(docs, tmp_dir) if docs else []
        if filter:
            doc_examples = [d for d in doc_examples if filter in d[0]]

        with multiprocessing.Pool(n_workers) as p:
            thunks = [p.apply_async(run_test, (n, f, milang, cc, modes, timeout, not update))
                      for n, f in tests]
            # Doc examples only need to run; the docs build shows their output.
            doc_thunks = [p.apply_async(run_test, (n, f, milang, cc, ["native"], timeout))
                          for n, f in doc_examples]
            results = [t.get() for t in thunks]
            doc_results = [t.get() for t in doc_thunks]

    counts = collections.Counter()
    for r in results + doc_results:
        if r["skipped"] and not r["failures"]:
            counts["skipped"] += 1
            continue
        counts[not r["failures"]] += 1
        for fmode, reason, out, err in r["failures"]:
            print("FAIL: {} [{}] ({})".format(r["name"], fmode, reason))
            labels = ("native stdout", "interpreter stdout") if fmode == "both" \
                else ("stdout", "stderr")
            for label, value in zip(labels, (out, err)):
                value = value.strip()
                if value:
                    print("---- {}:".format(label))
                    print("\n".join(value.splitlines()[:40]))
            print(8 * "-")

    if update:
        written = 0
        for r in results:
            if r["failures"] or r["skipped"] or os.path.exists(r["filename"] + ".errors"):
                continue
            expected_file = expected_path(r["filename"])
            old = open(expected_file, encoding="utf-8").read() if os.path.exists(expected_file) else None
            if old != r["native_out"]:
                with open(expected_file, "w", encoding="utf-8") as f:
                    f.write(r["native_out"])
                written += 1
        print("updated {} .expected file(s)".format(written))

    passed, failed = counts[True], counts[False]
    what = "tests" + (" + doc examples" if docs else "")
    print("{} passed, {} failed ({} {}; modes: {}){}".format(
        passed, failed, passed + failed, what, ", ".join(modes),
        "; {} skipped (what they use is not on the target)".format(counts["skipped"]) if counts["skipped"] else ""))
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    main(**vars(parser.parse_args()))
