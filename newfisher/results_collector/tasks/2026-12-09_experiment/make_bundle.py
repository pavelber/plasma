r"""Build the bundle for Slava: a ready-to-run folder + all results without raw Code2 output.

usage: python -I make_bundle.py <out_dir>
  <out_dir>\1_ready_to_run   Code2 exe, all inputs, settings.txt, experiment, FitSpectrum,
                             CollectResults, fit.txt (bounds of the last fit), README
  <out_dir>\2_results\...    each run: Params2.inp, settings.txt, logs, results\ (CollectResults);
                             each fit: fit.txt, fit_log/runs/result, fit_best_vs.dat;
                             plots
Raw Code2 output (*.dat in the run folders, ~15 MB per run) is left out: it is
reproduced by running Code2 with the Params2.inp kept in each run folder.
"""
import os, shutil, sys

HERE = os.path.dirname(os.path.abspath(__file__))
RC = os.path.dirname(os.path.dirname(HERE))          # results_collector
FITS = ['PQ3_Fr4_fit', 'PQ3_Fr4_fit2', 'PQ3_Fr4_fit3', 'PQ3_Fr4_fit4']
RUN_KEEP = {'Params2.inp', 'settings.txt', 'screen.log', 'collect_screen.txt', 'Timing.log'}


def cp(src, dst):
    os.makedirs(os.path.dirname(dst), exist_ok=True)
    shutil.copy2(src, dst)


def copy_run(src, dst):
    for f in os.listdir(src):
        if f in RUN_KEEP:
            cp(os.path.join(src, f), os.path.join(dst, f))
    r = os.path.join(src, 'results')
    if os.path.isdir(r):
        shutil.copytree(r, os.path.join(dst, 'results'))


def main(out):
    if os.path.exists(out):
        sys.exit('exists: ' + out)
    last = [f for f in FITS if os.path.isdir(os.path.join(HERE, f))][-1]
    src = os.path.join(HERE, last)
    ready = os.path.join(out, '1_ready_to_run')
    for f in os.listdir(src):
        p = os.path.join(src, f)
        if os.path.isfile(p) and (f.endswith('.inp') or f.endswith('.exe') or 'experiment' in f
                                  or f in ('settings.txt', 'fit.txt')):
            cp(p, os.path.join(ready, f))
    for f in ('FitSpectrum.exe', 'CollectResults.exe'):          # newest builds
        cp(os.path.join(RC, f), os.path.join(ready, f))
    cp(os.path.join(RC, 'README_fit.txt'), os.path.join(ready, 'README_fit_ru.txt'))

    res = os.path.join(out, '2_results')
    copy_run(os.path.join(HERE, 'PQ3_Fr4_single'), os.path.join(res, 'PQ3_Fr4_single'))
    for fit in FITS:
        d = os.path.join(HERE, fit)
        if not os.path.isdir(d):
            continue
        for f in os.listdir(d):
            p = os.path.join(d, f)
            if os.path.isfile(p) and (f.startswith('fit') or 'experiment' in f):
                cp(p, os.path.join(res, fit, f))
            elif os.path.isdir(p) and f.startswith('run_'):
                copy_run(p, os.path.join(res, fit, f))
    for f in os.listdir(HERE):
        p = os.path.join(HERE, f)
        if os.path.isfile(p) and (f.endswith(('.png', '.svg', '.csv')) or f == 'compare_exp.py'):
            cp(p, os.path.join(res, 'plots', f))
    print('done:', out)


if __name__ == '__main__':
    main(sys.argv[1])
