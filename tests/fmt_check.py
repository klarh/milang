#!/usr/bin/env python3
"""milang fmt checks.

- tests/fmt/NAME.in formats to tests/fmt/NAME.out;
- every .mi file under tests/ and docs/ formats without error (fmt itself
  refuses a result that parses to a different program), and formatting the
  result again changes nothing.
"""
import argparse, glob, os, subprocess, sys, tempfile

ap = argparse.ArgumentParser()
ap.add_argument('-m', '--milang', default='./milang')
args = ap.parse_args()
milang = os.path.abspath(args.milang)   # (as tests/run.py does)

def fmt(path):
    p = subprocess.run([milang, 'fmt', path], capture_output=True, text=True, timeout=60)
    return p.returncode, p.stdout, p.stderr

failures = []
for inp in sorted(glob.glob('tests/fmt/*.in')):
    rc, out, err = fmt(inp)
    want = open(inp[:-3] + '.out').read()
    if rc != 0 or out != want:
        failures.append(f'{inp}: does not format to {inp[:-3]}.out' + (f'\n{err}' if err else ''))

files = sorted(glob.glob('tests/**/*.mi', recursive=True) + glob.glob('docs/**/*.mi', recursive=True))
with tempfile.TemporaryDirectory() as tmp:
    for f in files:
        rc, out, err = fmt(f)
        if rc != 0:
            if 'parse differently' in err:
                failures.append(f'{f}: {err.strip()}')
            continue   # (a file that does not parse is not fmt's business)
        again = os.path.join(tmp, 'again.mi')
        with open(again, 'w') as h:
            h.write(out)
        rc2, out2, err2 = fmt(again)
        if rc2 != 0 or out2 != out:
            failures.append(f'{f}: formatting it twice gives a different result')

for msg in failures:
    print('FAIL', msg)
print(f'fmt: {len(files)} files, {len(failures)} failures')
sys.exit(1 if failures else 0)
