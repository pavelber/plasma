#!/usr/bin/env python3
"""Tests of the GNU Fortran port of Code4 against the original program.

  python tests/run_tests.py quick     cases "base" and "beam": 4 time steps against the results of
                                      the ORIGINAL Code4.exe (tests/golden/*.zip), and the
                                      same results with 1 thread and with several threads
  python tests/run_tests.py full      full run of the delivered inputs against orig/*.dat
                                      (results of V. Fisher's own run of Code4.exe)
  python tests/run_tests.py run [key ...]  full run in the folder run/, without comparison;
                                      keys are passed to the program (--fix-sigphi, --fix-missing)
  ... --threads N                     OMP_NUM_THREADS

Inputs are orig/*.inp; Params2.inp of the quick cases is changed as written in CASES.
Exit code 0 if everything agrees within the limits TOL, FEW.
"""
import glob
import os
import shutil
import subprocess
import sys
import time
import zipfile

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
ORIG = os.path.join(ROOT, 'orig')
WORK = os.path.join(HERE, '_work')
EXE = os.path.join(ROOT, 'Code4_gnu' + ('.exe' if os.name == 'nt' else ''))
sys.path.insert(0, HERE)
import compare  # noqa: E402

SHORT = {5: (' 2.5d-9', ' 0.13d-9'),     # StopTime: 4 time steps
         6: (' 2.0d-9', ' 0.09d-9')}     # tiInf: detailed print-outs are made in the third step
CASES = {
    'base': SHORT,
    # electron beam: 5% of electrons in Core, 3% in Halo (the delivered inputs have no beam)
    'beam': {**SHORT, 46: ('0.', '0.05', 10), 47: ('0.', '0.03', 9)},
}

# Limits of the deviation (see compare.py)
TOL = {'base': 0.02, 'full': 0.02,
       'beam': 0.05}   # NAG D01AHF of the original has errors up to 46% in some rates with an e-beam (README_ru.md)
# "Baranger" in *LineInfo.dat is a small difference of two level widths, and the widths of a few levels
# contain rates of transitions absent in Exc...inp, which cannot be repeated exactly (README_ru.md)
FEW = {'CoreLineInfo.dat': 1e-3, 'HaloLineInfo.dat': 1e-3}
FILES = [f + '.dat' for f in '''CoreInfo HaloInfo ZPopsCore ZPopsHalo PIR_Core PIR_Halo PowDet1 PowDet2 PowDet3
         Frames FrameGauLor SpInDi1 SpInDi2 SpInDi3 AlongCeLOS EffSpIns CoreEmiAbso HaloEmiAbso Image1 Image2
         Contacts LineList CoreLineInfo HaloLineInfo Happened'''.split()]
# orig/K6_vs_K13.dat is not compared: it was written on Sep 7 by another version, this Code4 does not write it


def prepare(folder, changes):
    shutil.rmtree(folder, ignore_errors=True)
    os.makedirs(folder)
    for f in glob.glob(os.path.join(ORIG, '*.inp')):
        shutil.copy(f, folder)
    path = os.path.join(folder, 'Params2.inp')
    with open(path, encoding='latin-1', newline='') as f:
        lines = f.read().split('\n')
    for n, (old, new, *count) in changes.items():
        if old not in lines[n - 1]:
            sys.exit(f'Params2.inp line {n}: no "{old}", were the inputs in orig/ changed?')
        lines[n - 1] = lines[n - 1].replace(old, new, *(count or [1]))
    with open(path, 'w', encoding='latin-1', newline='') as f:
        f.write('\n'.join(lines))


def run(folder, threads=None, keys=()):
    env = dict(os.environ)
    if threads:
        env['OMP_NUM_THREADS'] = str(threads)
    t = time.time()
    with open(os.path.join(folder, 'screen.txt'), 'w') as out:
        r = subprocess.run([EXE, *keys], cwd=folder, env=env, stdin=subprocess.DEVNULL,
                           stdout=out, stderr=subprocess.STDOUT)
    print(f'  run of {time.time() - t:.0f} s, folder {os.path.relpath(folder, ROOT)}')
    if r.returncode:
        with open(os.path.join(folder, 'screen.txt')) as f:
            print(''.join(f.readlines()[-15:]))
        sys.exit(f'program failed, code {r.returncode}')


def same_files(d1, d2):
    ok = True
    for f in sorted(os.listdir(d1)):
        if f.endswith('.dat'):
            with open(os.path.join(d1, f), 'rb') as a, open(os.path.join(d2, f), 'rb') as b:
                if a.read() != b.read():
                    print(f'  {f}: depends on the number of threads')
                    ok = False
    return ok


def quick(threads):
    ok = True
    for case, changes in CASES.items():
        print(f'Case {case}: port / original Code4.exe')
        d = os.path.join(WORK, case)
        prepare(d, changes)
        run(d, threads)
        gold = os.path.join(WORK, case + '_golden')
        shutil.rmtree(gold, ignore_errors=True)
        with zipfile.ZipFile(os.path.join(HERE, 'golden', case + '.zip')) as z:
            z.extractall(gold)
        ok &= compare.compare_dirs(gold, d, TOL[case], [f for f in FILES if os.path.exists(os.path.join(gold, f))], FEW)
    print('Case base with 1 thread: files must be identical')
    d1 = os.path.join(WORK, 'base_1thread')
    prepare(d1, CASES['base'])
    run(d1, 1)
    ok &= same_files(os.path.join(WORK, 'base'), d1)
    return ok


def full(threads):
    print('Full run: port / delivered orig/*.dat')
    d = os.path.join(WORK, 'full')
    prepare(d, {})
    run(d, threads)
    return compare.compare_dirs(ORIG, d, TOL['full'], FILES, FEW)


def main():
    a = sys.argv[1:]
    threads = None
    if '--threads' in a:
        i = a.index('--threads'); threads = int(a[i + 1]); del a[i:i + 2]
    what = a[0] if a else 'quick'
    if not os.path.exists(EXE):
        sys.exit(f'{EXE} not found: run make first')
    if what == 'run':
        d = os.path.join(ROOT, 'run')
        prepare(d, {})
        run(d, threads, a[1:])
        return
    if what not in ('quick', 'full'):
        sys.exit(__doc__)
    ok = quick(threads) if what == 'quick' else full(threads)
    print('PASSED' if ok else 'FAILED')
    sys.exit(0 if ok else 1)


if __name__ == '__main__':
    main()
