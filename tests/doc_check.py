"""Golden tests for `milang doc`: tests/doc/NAME.mi -> tests/doc/NAME.md.

Usage: python tests/doc_check.py -m path/to/milang [--update]
"""
import argparse, os, subprocess, sys

parser = argparse.ArgumentParser()
parser.add_argument("-m", "--milang", default="milang")
parser.add_argument("--update", action="store_true", help="Rewrite the .md files")
args = parser.parse_args()
# Like tests/run.py: a bare name means the binary in the current directory.
milang = os.path.abspath(args.milang)
here = os.path.join(os.path.dirname(os.path.abspath(__file__)), "doc")
failed = 0
for name in sorted(os.listdir(here)):
    if not name.endswith(".mi"):
        continue
    src = os.path.join(here, name)
    golden = src[:-3] + ".md"
    out = subprocess.run([milang, "doc", src], capture_output=True, text=True)
    if out.returncode != 0:
        failed += 1
        print("FAIL doc " + name + "\n" + out.stderr)
        continue
    if args.update:
        open(golden, "w").write(out.stdout)
    elif not os.path.exists(golden) or open(golden).read() != out.stdout:
        failed += 1
        print("FAIL doc " + name + " (output differs from " + os.path.basename(golden) + ")")
        print(out.stdout)
print("doc: %s" % ("all passed" if not failed else "%d failed" % failed))
sys.exit(1 if failed else 0)
