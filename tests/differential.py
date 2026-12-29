from collections import Counter
from pathlib import Path
import hashlib
import json
import subprocess
import sys
import tempfile
import urllib.request
from cases import C

INLINE = set('''bold italic underline strike-through verbatim code link timestamp
 footnote-reference subscript superscript entity latex-fragment macro target
 radio-target statistics-cookie line-break inline-src-block inline-babel-call
 export-snippet citation citation-reference'''.split())


def generate():
    for i, ch in enumerate(' abc-()\'"{}[]!?.,:;\\/+$~=<>@|_\t\u00a0\u201c\u2014'):
        for j, mark in enumerate('*/_+=~$'):
            yield f'edge-{i}-{j}', f'x{ch}{mark}a{mark} y\n\nx {mark}b{mark}{ch}y\n'
    for i, element in enumerate(('x', '#+begin_src c\nx\n#+end_src', ':a:\nx\n:end:',
                                 '| a |', '- abc', '#+title: hi', '* h', '-----', '# text',
                                 'CLOCK: [2020-01-01]', ': literal', '[fn:x] note',
                                 '#+call: f()', '#+begin: n\nx\n#+end:', '%%(x)',
                                 '\\begin{m}x\\end{m}', '', '#+begin_quote\nx\n#+end_quote')):
        yield f'affiliated-{i}', '#+CAPTION: *hi*\n#+NAME: n\n' + element + '\n'
    for i, (a, b) in enumerate((a, b) for a in '*/_+=~' for b in '*/_+=~'):
        yield f'nested-{i}', f'{a}one {b}two{b} three{a}\n\n{a}{b}x{b}{a}\n'
    for i, end in enumerate('.,_()[]!?:;~/=+-#%&\'"'):
        yield f'plain-{i}', f'https://here/path{end} end\n'


def fetch(directory):
    for line in Path('tests/corpus.txt').read_text().splitlines():
        name, path, expected = line.split()
        with urllib.request.urlopen('https://raw.githubusercontent.com/' + path, timeout=30) as response:
            data = response.read()
        if hashlib.sha256(data).hexdigest() != expected:
            raise ValueError(f'unexpected contents at {path}')
        file = directory/(name + '.org')
        file.write_bytes(data)
        yield file


def groups(paths):
    yield 'cases', C
    yield 'generated', dict(generate())
    text = C['y-mixed'] + C['n-bracket'] + C['x-frag'] + C['d-unclosed']
    yield 'prefixes', {f'prefix-{i}': text[:i] for i in range(len(text)+1)}
    if paths:
        yield 'public', {f'{i}-{p.stem}': p.read_bytes().decode() for i, p in enumerate(paths)}


def reference(data, lisp, base):
    src, out = base/'input', base/'output'
    src.mkdir(exist_ok=True)
    out.mkdir(exist_ok=True)
    for name, text in data.items():
        (src/(name+'.org')).write_bytes(text.encode())
    subprocess.run(['emacs', '-Q', '--batch', '-L', lisp, '-l', 'tests/reference.el', src, out], check=True)
    return {name: json.loads((out/name).read_text()) for name in data}


def normalized(text, rows):
    positions = [i for i in range(len(text)) if not text.startswith('\r\n', i)] + [len(text)]
    result = []
    for kind, a, b, *parts in rows:
        a, b = positions[a], positions[b]
        if kind == 'table-cell' and text[b-1:b] == '|':
            b -= 1
        while b > a and text[b-1] in ' \t\r\n':
            b -= 1
        while a < b and text[a] in ' \t\r\n':
            a += 1
        result.append([kind, a, b, *parts])
    return sorted(result, key=lambda r: (r[1], r[2], r[0]))


def datum(x):
    if isinstance(x, list):
        return '('+' '.join(map(datum, x))+')'
    if x is None:
        return '#f'
    return json.dumps(x, ensure_ascii=False)


def main(scheme, dirs, obj, lisp, *files):
    failures = 0
    with tempfile.TemporaryDirectory() as tmp:
        paths = list(map(Path, files)) or list(fetch(Path(tmp)))
        for group, data in groups(paths):
            base = Path(tmp)/group
            base.mkdir()
            ref = reference(data, lisp, base)
            answers = {n: normalized(t, ref[n]) for n, t in data.items()}
            if group == 'cases':
                golden = ''.join(datum([n, t, answers[n]])+'\n' for n, t in data.items())
                if Path('tests/answers.ss').read_text() != golden:
                    raise ValueError('checked-in answers differ from Org')
            with (base/'input.ss').open('w') as f:
                for n, t in data.items():
                    print(datum([n, t]), file=f)
            result = subprocess.run([scheme, '--libdirs', dirs, '--program', './'+obj+'/tests/dump.so', base/'input.ss'],
                                    stdout=subprocess.PIPE, text=True, check=True)
            scores = [[0,0,0], [0,0,0]]
            wrong = 0
            for line, (n, t) in zip(result.stdout.rstrip('\n').split('\n'), data.items(), strict=True):
                actual = json.loads(line)
                for i in range(2):
                    want, got = (Counter(datum(r) for r in rows if (r[0] in INLINE) == i)
                                 for rows in (answers[n], actual))
                    scores[i][0] += sum((want & got).values())
                    scores[i][1] += sum(want.values())
                    scores[i][2] += sum(got.values())
                    if want != got:
                        print(n, 'objects' if i else 'structure', 'missing', *list((want-got).elements()),
                              'extra', *list((got-want).elements()))
                        wrong += 1
            print(group, len(data), 'files: matched/ref/parsed', scores, flush=True)
            failures += (any(m < max(r, g)*.99 for m, r, g in scores) if group == 'public' else wrong)
    sys.exit(bool(failures))


if __name__ == '__main__':
    main(*sys.argv[1:])
