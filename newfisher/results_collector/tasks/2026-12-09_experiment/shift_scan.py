"""Effect of an energy shift of the model on the He-a + He-b residuals (Slava 2026-12-16).

For every run in Hea_compare\\<run>\\results the convolved model (conv_all of the LSF files) is
shifted by +d eV (model(E) -> model(E - d), i.e. the model moves to higher energy), linearly
interpolated to the experiment points, and RMS% = RMS / mean(exp) * 100 is computed as in
CollectResults. No Code2 runs.
Output: shift_scan.txt (same shift for He-a and He-b; independent shifts).
"""
import os, sys, glob, bisect

HERE = os.path.dirname(os.path.abspath(__file__))
HC = os.path.join(HERE, 'Hea_compare')
EXP = {'a': 'Fr4-PQ3-Hea-experiment-for Pavlik.txt', 'b': 'Fr4-PQ3-Heb-experiment-for Pavlik.txt'}
LSF = {'a': '12.8-13.3', 'b': '15.05-15.6'}
SHIFTS = [x * 0.5 for x in range(-8, 25)]     # -4 .. 12 eV


def read_cols(path, cols):
    out = [[] for _ in cols]
    with open(path, encoding='utf-8', errors='replace') as f:
        for line in f:
            p = line.replace(',', '.').split()
            try:
                v = [float(p[c]) for c in cols]
            except (ValueError, IndexError):
                continue
            for o, x in zip(out, v):
                o.append(x)
    return out


def interp(xs, ys, x):
    i = bisect.bisect_left(xs, x)
    if i <= 0:
        return ys[0]
    if i >= len(xs):
        return ys[-1]
    t = (x - xs[i - 1]) / (xs[i] - xs[i - 1])
    return ys[i - 1] + t * (ys[i] - ys[i - 1])


def table():
    rows = {}
    with open(os.path.join(HC, 'hea_table.txt'), encoding='utf-8') as f:
        for line in f:
            p = line.split()
            if len(p) > 5 and p[0].startswith('PQ3'):
                rows[p[0]] = (float(p[1]), float(p[2]), float(p[3]), float(p[4]))
    return rows


def main():
    exp = {}
    for w in 'ab':
        e, y = read_cols(os.path.join(HERE, EXP[w]), (0, 1))
        lo, hi = map(float, LSF[w].split('-'))
        sel = [(a, b) for a, b in zip(e, y) if lo <= a <= hi]
        exp[w] = ([a for a, _ in sel], [b for _, b in sel], sum(b for _, b in sel) / len(sel))
    par = table()
    res = {}                      # run -> {w: [pct per shift]}
    for run in sorted(par):
        r = {}
        for w in 'ab':
            fs = glob.glob(os.path.join(HC, run, 'results', '%s_LSF_%s.dat' % (run, LSF[w])))
            if not fs:
                break
            E, M = read_cols(fs[0], (0, 3))
            xe, ye, mean = exp[w]
            pct = []
            for d in SHIFTS:
                s = 0.0
                for x, y in zip(xe, ye):
                    m = interp(E, M, x - d / 1000.0)
                    s += (m - y) ** 2
                pct.append(100 * (s / len(xe)) ** 0.5 / mean)
            r[w] = pct
        if len(r) == 2:
            res[run] = r
    L = []
    L.append('# Energy shift d of the model (model moved to higher energy by d eV), all %d runs of hea_table.txt' % len(res))
    L.append('# RMS%% = RMS / mean(exp) * 100 as in CollectResults; sum = He-a %% + He-b %%')
    L.append('# ranges: runs with sum <= 1.1 * best sum at this shift')
    L.append('')
    L.append('Same shift for He-a and He-b: best run at each shift')
    L.append('%6s  %-24s %6s %10s %6s  %7s %7s %7s | %4s  %-11s %-19s %-11s' %
             ('d_eV', 'best run', 'Te', 'ne', 'R', 'Hea%', 'Heb%', 'sum', 'n', 'Te range', 'ne range', 'R range'))
    for k, d in enumerate(SHIFTS):
        sums = {run: r['a'][k] + r['b'][k] for run, r in res.items()}
        b = min(sums, key=sums.get)
        near = [run for run in sums if sums[run] <= 1.1 * sums[b]]
        te = [par[x][0] for x in near]; ne = [par[x][1] for x in near]; R = [par[x][2] for x in near]
        Te, n_e, Rb, _ = par[b]
        L.append('%6.1f  %-24s %6.0f %10.3g %6.1f  %7.2f %7.2f %7.2f | %4d  %4.0f-%-6.0f %.3g-%-11.3g %4.1f-%-6.1f' %
                 (d, b, Te, n_e, Rb, res[b]['a'][k], res[b]['b'][k], sums[b], len(near),
                  min(te), max(te), min(ne), max(ne), min(R), max(R)))
    L.append('')
    L.append('Independent shifts: best He-a shift and best He-b shift for selected runs')
    L.append('%-24s %6s %10s %6s | %7s %6s %7s | %7s %6s %7s' %
             ('run', 'Te', 'ne', 'R', 'Hea%_0', 'd_a', 'Hea%', 'Heb%_0', 'd_b', 'Heb%'))
    i0 = SHIFTS.index(0.0)
    best_sum = sorted(res, key=lambda x: res[x]['a'][i0] + res[x]['b'][i0])[:5]
    pick = ['PQ3_Fr4_single', 'PQ3_Fr4_fit4_run_029', 'PQ3_Fr4_fit4_run_011'] + best_sum
    for run in dict.fromkeys(pick):
        if run not in res:
            continue
        r = res[run]
        ka = min(range(len(SHIFTS)), key=lambda k: r['a'][k])
        kb = min(range(len(SHIFTS)), key=lambda k: r['b'][k])
        Te, n_e, Rb, _ = par[run]
        L.append('%-24s %6.0f %10.3g %6.1f | %7.2f %6.1f %7.2f | %7.2f %6.1f %7.2f' %
                 (run, Te, n_e, Rb, r['a'][i0], SHIFTS[ka], r['a'][ka], r['b'][i0], SHIFTS[kb], r['b'][kb]))
    L.append('')
    L.append('Independent shifts, best over all runs: min over runs and (d_a, d_b) of the sum')
    best = None
    for run, r in res.items():
        ka = min(range(len(SHIFTS)), key=lambda k: r['a'][k])
        kb = min(range(len(SHIFTS)), key=lambda k: r['b'][k])
        s = r['a'][ka] + r['b'][kb]
        if best is None or s < best[0]:
            best = (s, run, SHIFTS[ka], SHIFTS[kb], r['a'][ka], r['b'][kb])
    s, run, da, db, pa, pb = best
    Te, n_e, Rb, _ = par[run]
    L.append('  %s  Te %.0f ne %.3g R %.1f: d_a %.1f eV (He-a %.2f%%), d_b %.1f eV (He-b %.2f%%), sum %.2f%%'
             % (run, Te, n_e, Rb, da, pa, db, pb, s))
    out = os.path.join(HERE, 'shift_scan.txt')
    with open(out, 'w', encoding='utf-8') as f:
        f.write('\n'.join(L) + '\n')
    print('\n'.join(L))


if __name__ == '__main__':
    main()
