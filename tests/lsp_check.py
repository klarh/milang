#!/usr/bin/env python3
"""milang lsp: a client session over tests/lsp/ (diagnostics, hover,
definition, symbols, formatting, shutdown), checked against what the
server should answer."""
import argparse, json, os, pathlib, subprocess, sys

ap = argparse.ArgumentParser()
ap.add_argument('-m', '--milang', default='./milang')
args = ap.parse_args()
milang = os.path.abspath(args.milang)
proj = os.path.abspath('tests/lsp')
p = subprocess.Popen([milang, 'lsp'], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                     stderr=subprocess.DEVNULL, cwd=proj)
nid = [0]

def send(method, params, req=True):
    msg = {'jsonrpc': '2.0', 'method': method, 'params': params}
    if req:
        nid[0] += 1
        msg['id'] = nid[0]
    b = json.dumps(msg).encode()
    p.stdin.write(b'Content-Length: %d\r\n\r\n' % len(b) + b)
    p.stdin.flush()
    return msg.get('id')

def recv():
    n = None
    while True:
        line = p.stdout.readline()
        if not line:
            sys.exit('FAIL lsp: the server stopped')
        line = line.strip()
        if not line:
            break
        if line.lower().startswith(b'content-length:'):
            n = int(line.split(b':')[1])
    return json.loads(p.stdout.read(n))

def until(pred):
    while True:
        m = recv()
        if pred(m):
            return m

def request(method, params):
    i = send(method, params)
    return until(lambda m: m.get('id') == i).get('result')

def diags(uri):
    m = until(lambda m: m.get('method') == 'textDocument/publishDiagnostics'
              and m['params']['uri'] == uri)
    return [(d['range']['start']['line'], d['range']['start']['character'], d['severity'], d['message'])
            for d in m['params']['diagnostics']]

failures = []
def expect(what, got, want):
    if got != want:
        failures.append(f'{what}:\n  got  {got!r}\n  want {want!r}')

path = os.path.join(proj, 'main.mi')
uri = pathlib.Path(path).as_uri()
text = open(path).read()
caps = request('initialize', {'processId': None, 'rootUri': pathlib.Path(proj).as_uri(), 'capabilities': {}})['capabilities']
expect('capabilities', sorted(caps), ['definitionProvider', 'documentFormattingProvider',
                                      'documentSymbolProvider', 'hoverProvider', 'inlayHintProvider',
                                      'textDocumentSync'])
send('initialized', {}, False)
send('textDocument/didOpen', {'textDocument': {'uri': uri, 'languageId': 'milang', 'version': 1, 'text': text}}, False)
expect('diagnostics', diags(uri), [])

def at(line, ch):
    return {'textDocument': {'uri': uri}, 'position': {'line': line, 'character': ch}}
def hover(line, ch):
    r = request('textDocument/hover', at(line, ch))
    return r['contents']['value'].strip() if r else None
def definition(line, ch):
    r = request('textDocument/definition', at(line, ch))
    return (os.path.basename(r['uri'][7:]), r['range']['start']['line'], r['range']['start']['character']) if r else None

expect('hover g.area', hover(4, 25), '```milang\narea w h\n```\n\nThe area of a rectangle.')
expect('hover total', hover(8, 20), '```milang\ntotal xs\n```\n\nSum of the areas.')
expect('hover a parameter', hover(3, 7), '```milang\nxs\n```\n\nparameter of `total`')
expect('hover a lambda parameter', hover(9, 32), None)
expect('hover map', hover(9, 20), '```milang\nmap : (a : b) : List : List\n```\n\nApply function to each element (or to `Just` value).')
expect('definition g.area', definition(4, 25), ('geom.mi', 3, 0))
expect('definition step', definition(5, 7), ('main.mi', 4, 2))
expect('definition x', definition(4, 28), ('main.mi', 4, 2))

# compile time's hints: on the binding computed at compile time, not the cheap one
cpath = os.path.join(proj, 'costly.mi')
curi = pathlib.Path(cpath).as_uri()
send('textDocument/didOpen', {'textDocument': {'uri': curi, 'languageId': 'milang', 'version': 1, 'text': open(cpath).read()}}, False)
expect('costly diagnostics', diags(curi), [])
hints = request('textDocument/inlayHint', {'textDocument': {'uri': curi},
                'range': {'start': {'line': 0, 'character': 0}, 'end': {'line': 9, 'character': 0}}})
expect('inlay hint lines', [h['position']['line'] for h in hints], [2])
expect('inlay hint label', all(h['label'].startswith('⏱ compile: ') and 'GiB run' in h['label'] for h in hints), True)
send('textDocument/didClose', {'textDocument': {'uri': curi}}, False)

# a value defined again in a block: the outline shows it as written, and a
# use is of the definition on the last line before it
rpath = os.path.join(proj, 'rebind.mi')
ruri = pathlib.Path(rpath).as_uri()
send('textDocument/didOpen', {'textDocument': {'uri': ruri, 'languageId': 'milang', 'version': 1, 'text': open(rpath).read()}}, False)
expect('rebind diagnostics', diags(ruri), [])
def rdef(line, ch):
    r = request('textDocument/definition', {'textDocument': {'uri': ruri}, 'position': {'line': line, 'character': ch}})
    return r['range']['start']['line'] if r else None
expect('rebind: the result', rdef(4, 3), 3)
expect('rebind: its own right-hand side', rdef(3, 9), 2)
expect('rebind: the second definition', rdef(3, 3), 3)
expect('rebind symbols', [(s['name'], [c['name'] for c in s.get('children', [])])
                          for s in request('textDocument/documentSymbol', {'textDocument': {'uri': ruri}})],
       [('f', ['acc', 'acc']), ('main', [])])
send('textDocument/didClose', {'textDocument': {'uri': ruri}}, False)

def names(ss):
    return [(s['name'], s['kind'], names(s.get('children', []))) for s in ss]
expect('symbols', names(request('textDocument/documentSymbol', {'textDocument': {'uri': uri}})),
       [('g', 2, []), ('total', 12, [('step', 12, [])]), ('main', 12, [])])

messy = text.replace('  fold step 0 xs', '    fold  stp 0 xs').replace('  step acc', '    step acc')
send('textDocument/didChange', {'textDocument': {'uri': uri, 'version': 2}, 'contentChanges': [{'text': messy}]}, False)
expect('undefined name', diags(uri), [(5, 10, 1, 'total: undefined name: stp')])
edits = request('textDocument/formatting', {'textDocument': {'uri': uri}, 'options': {}})
expect('formatting', [e['newText'] for e in edits], [text.replace('step 0 xs', 'stp 0 xs')])

send('textDocument/didChange', {'textDocument': {'uri': uri, 'version': 3},
     'contentChanges': [{'text': 'main world =\n  world.io.println (1 +\n'}]}, False)
expect('parse error', [d[:3] for d in diags(uri)], [(1, 19, 1)])
send('textDocument/didChange', {'textDocument': {'uri': uri, 'version': 4},
     'contentChanges': [{'text': 'x = import "nope.mi"\nmain world = world.io.println 1\n'}]}, False)
expect('import error', diags(uri), [(0, 0, 1, 'x: import not found: nope.mi')])
# (a burst of edits: only the last is checked)
for v in range(5, 25):
    send('textDocument/didChange', {'textDocument': {'uri': uri, 'version': v},
         'contentChanges': [{'text': 'main world = world.io.println y%d\n' % v}]}, False)
m = until(lambda m: m.get('method') == 'textDocument/publishDiagnostics')
expect('burst of edits', (m['params']['version'], m['params']['diagnostics'][0]['message']), (24, 'main: undefined name: y24'))

expect('shutdown', request('shutdown', None), None)
send('exit', None, False)
expect('exit status', p.wait(timeout=30), 0)

for f in failures:
    print('FAIL lsp', f)
print(f'lsp: {len(failures)} failures')
sys.exit(1 if failures else 0)
