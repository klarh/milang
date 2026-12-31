#!/usr/bin/env python3
"""milang repl: each tests/repl/NAME.txt fed to it as input (its lines
typed, one after another), what it prints checked against NAME.out (the
values, in order) and NAME.err (the errors and warnings, in order)."""
import argparse, glob, os, re, subprocess, sys

ap = argparse.ArgumentParser()
ap.add_argument('-m', '--milang', default='./milang')
args = ap.parse_args()
milang = os.path.abspath(args.milang)
failures = 0
for inp in sorted(glob.glob('tests/repl/*.txt')):
    base = inp[:-4]
    r = subprocess.run([milang, 'repl'], stdin=open(inp, 'rb'), capture_output=True,
                       cwd=os.path.dirname(inp), timeout=300)
    # (the prompts are written before each input is read: without a
    # terminal they run into what follows them)
    # (and where the locale has no λ, the prompt is ?>)
    out = [l for l in re.sub(r'(?:λ|\?)> |\.\. ', '\n', r.stdout.decode('utf-8', 'replace').replace('\r', '')).split('\n')
           if l.strip() and not l.startswith('milang REPL')]
    # (Windows ends lines with \r\n)
    err = [l for l in r.stderr.decode('utf-8', 'replace').replace('\r', '').split('\n') if l.strip()]
    for name, got, path in [('stdout', out, base + '.out'), ('stderr', err, base + '.err')]:
        want = [l for l in open(path).read().split('\n') if l.strip()]
        if got != want:
            failures += 1
            print(f'FAIL {inp} ({name}):')
            for l in got: print('  got  ' + l)
            for l in want: print('  want ' + l)
    if r.returncode != 0:
        failures += 1
        print(f'FAIL {inp}: exit {r.returncode}')
print(f'repl: {failures} failures')
sys.exit(1 if failures else 0)
