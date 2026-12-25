#!/usr/bin/env python3
"""Comparison of two sets of Code4 output files (*.dat).

  python tests/compare.py REF_DIR NEW_DIR [--tol X] [--files a.dat,b.dat]

All numbers of every file are compared as columns of a table. The deviation is
|new-ref| / max(|ref|, 1e-3 of the largest |ref| in this column of this file), so numbers that
are negligible in their column do not matter. One unit of the last printed digit is
always allowed. Text (titles) is compared as words. Prints the median, the 99th percentile and
the maximum of the deviation for every file; exit code 1 if something is beyond --tol
(default 0.05), or the texts or numbers of lines differ.
"""
import os
import re
import sys

NUM = re.compile(r'(?<![A-Za-z_\d.])[-+]?(?:\d+\.?\d*|\.\d+)(?:E[-+]?\d+)?(?![A-Za-z_])')


def val(t):
    return float(t)


def unit(t):
    """One unit of the last printed digit."""
    m, _, e = t.partition('E')
    return 10.0 ** ((int(e) if e else 0) - (len(m.split('.')[1]) if '.' in m else 0))


def split(line):
    return NUM.findall(line), NUM.sub('#', line).split()


def read(path):
    lines = open(path, errors='replace').read().split('\n')
    while lines and not lines[-1].strip():
        lines.pop()
    return lines


def compare_file(pa, pb):
    """-> dict: n, med, p99, worst, where, text (number of lines whose text differs), or error."""
    la, lb = read(pa), read(pb)
    if len(la) != len(lb):
        return {'error': f'number of lines {len(la)} / {len(lb)}'}
    rows, text, first, top = [], 0, '', {}
    for i, (a, b) in enumerate(zip(la, lb), 1):
        na, ta = split(a)
        nb, tb = (na, ta) if a == b else split(b)
        if ta != tb or len(na) != len(nb):
            text += 1
            first = first or f'line {i}: {a.strip()[:70]!r} / {b.strip()[:70]!r}'
            continue
        key = (len(na), ' '.join(t for t in ta if t != '#')[:20])
        for j, (x, y) in enumerate(zip(na, nb)):
            fx = val(x)
            k = key + (j,)
            top[k] = max(top.get(k, 0.), abs(fx))
            rows.append((k, i, x, y, fx))
    dev = []
    for k, i, x, y, fx in rows:
        d = 0. if x == y else abs(val(y) - fx)
        if d and d <= 1.001 * max(unit(x), unit(y)):
            d = 0.
        dev.append((d / max(abs(fx), 1e-3 * top[k], 1e-300), i, x, y))
    if not dev:
        return {'n': 0, 'med': 0., 'p99': 0., 'worst': 0., 'where': '', 'text': text, 'first': first}
    dev.sort(key=lambda r: r[0])
    w = dev[-1]
    return {'n': len(dev), 'med': dev[len(dev) // 2][0], 'p99': dev[int(.99 * (len(dev) - 1))][0],
            'dev': [q[0] for q in dev], 'worst': w[0], 'where': f'line {w[1]}: {w[2]} / {w[3]}' if w[0] else '',
            'text': text, 'first': first}


def compare_dirs(ref, new, tol=0.05, files=None, few=None):
    """few: {file: share of its numbers that may be beyond tol}. -> True if all is within the limits."""
    files = files or sorted(f for f in os.listdir(ref) if f.endswith('.dat'))
    ok = True
    print(f'  {"file":18s} {"numbers":>8s} {"median":>8s} {"p99":>8s} {"max":>8s}')
    for f in files:
        pb = os.path.join(new, f)
        if not os.path.exists(pb):
            print(f'  {f:18s} MISSING')
            ok = False
            continue
        r = compare_file(os.path.join(ref, f), pb)
        if 'error' in r:
            print(f'  {f:18s} DIFFERENT: {r["error"]}')
            ok = False
            continue
        nout = sum(d > tol for d in r.get('dev', ()))
        allowed = int((few or {}).get(f, 0.) * r['n'])
        if nout > allowed or r['text']:
            ok = False
        verdict = 'ok' if not nout else f'{nout} beyond {tol}' + (f' (allowed {allowed})' if allowed else '')
        print(f'  {f:18s} {r["n"]:8d} {r["med"]:8.1e} {r["p99"]:8.1e} {r["worst"]:8.1e}'
              f'  {verdict}  {r["where"]}')
        if r['text']:
            print(f'  {"":18s} text differs in {r["text"]} lines, first: {r["first"]}')
    return ok


def main():
    a = sys.argv[1:]
    tol, files = 0.05, None
    if '--tol' in a:
        i = a.index('--tol'); tol = float(a[i + 1]); del a[i:i + 2]
    if '--files' in a:
        i = a.index('--files'); files = a[i + 1].split(','); del a[i:i + 2]
    if len(a) != 2:
        sys.exit(__doc__)
    ok = compare_dirs(a[0], a[1], tol, files)
    print('AGREE' if ok else 'DIFFERENT')
    sys.exit(0 if ok else 1)


if __name__ == '__main__':
    main()
