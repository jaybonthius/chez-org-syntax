from collections import Counter
from pathlib import Path
import hashlib
import json
import subprocess
import sys
import tempfile
import urllib.request
from cases import C

INLINE = set('''table-cell bold italic underline strike-through verbatim code link timestamp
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


def combinations():
    objects = ['*abc*', '/abc/', '_abc_', '+abc+', '=abc=', '~abc~', '[[a][b]]', 'https://abc',
               '<https:abc>', '<2027-01-01>', '[fn:a]', '[fn::text]', 'x_{a}', 'x^2', '\\alpha',
               '$z$', '{{{m}}}', '<<abc>>', '<<<abc>>>', '[1/2]', '\\\\', 'src_c{x}',
               'call_f(x)', '@@html:ok@@', '[cite:@abc]', 'beacon']
    contexts = ['p %s', '* h %s', '- tag %s :: x', '| a %s |', '#+caption: a %s\ntext',
                '#+caption[a %s]: long\ntext', '#+begin_verse\na %s\n#+end_verse',
                '[[a][b %s]]', 'a [fn::b %s]', 'a [cite:see %s;@abc]', 'a [cite:@abc; see %s]',
                'a [cite:see %s @abc]', 'a [cite:@abc see %s]', '<<<a %s>>>', 'a *b %s*',
                'a /b %s/', 'a +b %s+', 'a _b %s_', 'a ~b %s~', 'a =b %s=', 'x_{b %s}', 'x^{b %s}']
    for i, context in enumerate(contexts):
        for j, obj in enumerate(objects):
            for k, inner in enumerate(('%s', '*inner %s*', 'x_{inner %s}',
                                       '%s end', '*inner %s end*', 'x_{inner %s end}')):
                text = context % (inner % obj)
                if obj == 'beacon':
                    text += '\n\n<<<beacon>>>'
                yield f'context-{i}-{j}-{k}', text + '\n'
    for ch in range(33, 127):
        if not chr(ch).isalnum():
            yield f'cite-key-{ch}', f'x [cite:@one{chr(ch)}two]\n'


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
    yield 'contexts', dict(combinations())
    yield 'registered', {name: f'{name}:abc <{name}:abc> [[{name}:abc]]\n' for name in ('x_y', '2go')}
    documents = [C['y-mixed'] + C['n-bracket'] + C['x-frag'] + C['d-unclosed'],
                 '* NEXT title\n#+TODO: NEXT | DONE\n* DONE first\n',
                 '#+caption[small [v2]]: With *emphasis*\n| a |\n#+begin_src sh -n5 -k :x 2\n,* foo\n#+end_src\n',
                 '<<<*Fast* train>>>\nThe *Fast* train is here.\n[cite:cf.;@john;@lee; end]\n',
                 '* TODO Check\r\nDEADLINE: <2026-12-29 Tue 12:45-13:45>\r\n- [X] 🐟\r\n',
                 '- outer\n  - inner\n    #+begin_quote\n    *bold*\n    #+end_quote\n- next\n',
                 '* WAIT work\n#+SEQ_TODO: WAIT(w) NEXT(n) | FINISHED(f)\n** FINISHED child\n',
                 '#+caption[see [1/2]]: *Totals*\n| a | b |\n#+TBLFM: $1=$2\n\n#+begin_src sh +n3 -r :x 1\nls\n#+end_src\n',
                 '<<<*Blue* lake>>>\n*Blue* lake [cite:  @a;  @b  ] [cite:@c *[cite:@d *x*]*]\n',
                 'x ~one\r\ntwo~ then =one\r\ntwo= and \\(a\r\nb\\)\r\n',
                 '- one\n  - two\n    #+begin_quote\n    [[x][read]]\n    #+end_quote\n- three\n',
                 '#+call: pipe(x=add(1,2))[:cache yes]\n',
                 '#+call: f[args](x=nest(a,b))[:results value]\n']
    yield 'prefixes', {f'typed-{i}-{k}': text[:k] for i, text in enumerate(documents) for k in range(len(text)+1)}
    yield 'deletions', {f'cut-{i}-{k}': text[:k]+text[k+1:] for i, text in enumerate(documents) for k in range(len(text))}
    if paths:
        yield 'public', {f'{i}-{p.stem}': p.read_bytes().decode() for i, p in enumerate(paths)}


def reference(data, lisp, base, types=()):
    src, out = base/'input', base/'output'
    src.mkdir(exist_ok=True)
    out.mkdir(exist_ok=True)
    for name, text in data.items():
        (src/(name+'.org')).write_bytes(text.encode())
    subprocess.run(['emacs', '-Q', '--batch', '-L', lisp, '-l', 'tests/reference.el', src, out, *types], check=True)
    return {name: json.loads((out/name).read_text()) for name in data}


def normalized(text, rows):
    positions = [i for i in range(len(text)) if not (i and text[i-1:i+1] == '\r\n')] + [len(text)]
    def original(row):
        kind, a, b, *rest = row
        return [kind, positions[a], positions[b], *rest]

    result = []
    for row in rows:
        kind, a, b, parent, *parts = original(row)
        if kind in ('planning', 'clock'):
            parts = [original(x) if isinstance(x, list) else x for x in parts]
        result.append([kind, a, b, original(parent), *parts])
    return sorted(result, key=lambda r: (r[1], r[2], r[0]))


def datum(x):
    if isinstance(x, list):
        return '('+' '.join(map(datum, x))+')'
    if x is None:
        return '#f'
    if isinstance(x, str) and any(ord(c) < 32 and c not in '\n\t\r' for c in x):
        return '"' + ''.join(f'\\x{ord(c):x};' if ord(c) < 32 else json.dumps(c, ensure_ascii=False)[1:-1]
                             for c in x) + '"'
    return json.dumps(x, ensure_ascii=False)


def main(scheme, dirs, obj, lisp, *files):
    failures = 0
    with tempfile.TemporaryDirectory() as tmp:
        paths = list(map(Path, files)) or list(fetch(Path(tmp)))
        for group, data in groups(paths):
            base = Path(tmp)/group
            base.mkdir()
            types = list(data) if group == 'registered' else []
            ref = reference(data, lisp, base, types)
            answers = {n: normalized(t, ref[n]) for n, t in data.items()}
            if group == 'cases':
                golden = ''.join(datum([n, t, answers[n]])+'\n' for n, t in data.items())
                if Path('tests/answers.ss').read_text() != golden:
                    raise ValueError('checked-in answers differ from Org')
            with (base/'input.ss').open('w') as f:
                for n, t in data.items():
                    print(datum([n, t, types]), file=f)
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
