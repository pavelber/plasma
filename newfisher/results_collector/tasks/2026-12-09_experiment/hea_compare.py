r"""He-a (and He-b) residuals for all finished Code2 runs, without new Code2 runs.

usage: python -I hea_compare.py
For PQ3_Fr4_single and every PQ3_Fr4_fit*\run_NNN makes Hea_compare\<fit>_<run>\ with hard
links to the run's files (Code2 output, *.inp), CollectResults.exe, settings_hea_heb.txt
(as settings.txt, both lsf lines) and both experiment files, runs CollectResults there and
reads results\*_vs_*.dat. Writes Hea_compare\hea_table.txt sorted by the He-a RMS.
"""
import os, subprocess, glob

HERE = os.path.dirname(os.path.abspath(__file__))
RC = os.path.dirname(os.path.dirname(HERE))
OUT = os.path.join(HERE, 'Hea_compare')
EXP = {'Hea': 'Fr4-PQ3-Hea-experiment-for Pavlik.txt', 'Heb': 'Fr4-PQ3-Heb-experiment-for Pavlik.txt'}
SETTINGS = os.path.join(HERE, 'settings_hea_heb.txt')


def link(src, dst):
    try:
        os.link(src, dst)
    except OSError:
        import shutil
        shutil.copy2(src, dst)


def params():
    """(fit, run) -> (Te eV, ne, R mcm, N_Kr %) from fit_runs.txt"""
    P = {('PQ3_Fr4_single', ''): (4200.0, 1.8e24, 44.0, 29.0)}   # nKr 1.94e20 there: N_Kr 29 %
    for fr in glob.glob(os.path.join(HERE, 'PQ3_Fr4_fit*', 'fit_runs.txt')):
        fit = os.path.basename(os.path.dirname(fr))
        for line in open(fr):
            p = line.split()
            if len(p) < 15 or not p[0].isdigit() or p[14] != 'ok':
                continue
            P[(fit, 'run_%03d' % int(p[0]))] = (float(p[1]), float(p[2]), float(p[3]), float(p[5]))
    return P


def metrics(vs):
    e, m, x = [], [], []
    for line in open(vs):
        p = line.split()
        try:
            v = [float(t) for t in p]
        except ValueError:
            continue
        if len(v) >= 4:
            x.append(v[0]); e.append(v[1]); m.append(v[3])
    n = len(e)
    rms = (sum((m[i] - e[i]) ** 2 for i in range(n)) / n) ** 0.5
    mean = sum(e) / n
    trap = lambda y: sum((x[i + 1] - x[i]) * (y[i + 1] + y[i]) / 2 for i in range(n - 1))
    k = sum(m[i] * e[i] for i in range(n)) / sum(mi * mi for mi in m)
    ie = max(range(n), key=lambda i: e[i]); im = max(range(n), key=lambda i: m[i])
    return dict(rms=rms, pct=100 * rms / mean, area=trap(m) / trap(e), k=k,
                peak=m[im] / e[ie], dpk=1000 * (x[im] - x[ie]))


def main():
    os.makedirs(OUT, exist_ok=True)
    P = params()
    rows = []
    for (fit, run), par in sorted(P.items()):
        src = os.path.join(HERE, fit, run) if run else os.path.join(HERE, fit)
        name = fit + ('_' + run if run else '')
        d = os.path.join(OUT, name)
        res = {}
        if not os.path.isdir(os.path.join(d, 'results')):
            os.makedirs(d, exist_ok=True)
            for f in os.listdir(src):
                p = os.path.join(src, f)
                if (os.path.isfile(p) and 'experiment' not in f.lower()
                        and f.lower() not in ('settings.txt', 'collectresults.exe', 'collect_screen.txt')
                        and not os.path.exists(os.path.join(d, f))):
                    link(p, os.path.join(d, f))
            link(os.path.join(RC, 'CollectResults.exe'), os.path.join(d, 'CollectResults.exe'))
            link(SETTINGS, os.path.join(d, 'settings.txt'))
            for f in EXP.values():
                link(os.path.join(HERE, f), os.path.join(d, f))
            with open(os.path.join(d, 'collect_screen.txt'), 'w') as so:
                subprocess.run([os.path.join(d, 'CollectResults.exe')], cwd=d,
                               stdin=subprocess.DEVNULL, stdout=so, stderr=subprocess.STDOUT)
        for key, f in EXP.items():
            vs = glob.glob(os.path.join(d, 'results', '*_vs_' + os.path.splitext(f)[0] + '.dat'))
            if vs:
                res[key] = metrics(vs[0])
        if len(res) == 2:
            rows.append((name, par, res))
        print(name, 'ok' if len(res) == 2 else 'NO RESULT', flush=True)
    rows.sort(key=lambda r: r[2]['Hea']['rms'])
    with open(os.path.join(OUT, 'hea_table.txt'), 'w', encoding='utf-8') as f:
        f.write('# He-a and He-b residuals (conv_all - experiment) for all runs, sorted by He-a RMS\n'
                '# RMS in J/keV/sr/ns; pct = RMS/mean(exp) %; area, peak = model/exp (peak = highest point)\n')
        f.write('%-24s %7s %10s %6s %6s | %8s %6s %6s %6s %6s | %8s %6s %6s %6s\n' % (
            'run', 'Te_eV', 'ne_cm3', 'R_mcm', 'NKr%', 'Hea_RMS', 'pct', 'area', 'peak', 'k',
            'Heb_RMS', 'pct', 'area', 'k'))
        for name, (te, ne, r, nkr), res in rows:
            a, b = res['Hea'], res['Heb']
            f.write('%-24s %7.0f %10.4g %6.2f %6s | %8.4f %6.2f %6.3f %6.3f %6.3f | %8.4f %6.2f %6.3f %6.3f\n' % (
                name, te, ne, r, '%.1f' % nkr if nkr is not None else '-', a['rms'], a['pct'], a['area'],
                a['peak'], a['k'], b['rms'], b['pct'], b['area'], b['k']))
    print('table:', os.path.join(OUT, 'hea_table.txt'), len(rows), 'runs')


if __name__ == '__main__':
    main()
