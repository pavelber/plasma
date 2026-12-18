r"""Summary sheet for Slava: He-a and He-b side by side for the candidate fits + metrics.

usage: python -I make_sheet.py
Reads Hea_compare\hea_table.txt (from hea_compare.py) and Hea_compare\<run>\results\*_LSF_*.dat,
writes Hea_Heb_sheet\*.svg plots and Hea_Heb_sheet\PQ3_Fr4_Hea_Heb.html; print it to PDF with Edge.
"""
import os, subprocess, sys, html

HERE = os.path.dirname(os.path.abspath(__file__))
SHEET = os.path.join(HERE, 'Hea_Heb_sheet')
EXP = {'a': 'Fr4-PQ3-Hea-experiment-for Pavlik.txt', 'b': 'Fr4-PQ3-Heb-experiment-for Pavlik.txt'}
LSF = {'a': '12.8-13.3', 'b': '15.05-15.6'}

# (run in hea_table, title, why it is shown)
CAND = [
    ('PQ3_Fr4_single', 'Фит слайда 9', 'параметры из рамки слайда 9 (Te 4.2 keV, ne 1.8e24, R 44 мкм)'),
    ('PQ3_Fr4_fit4_run_029', 'Лучший по He-β', 'наименьшая невязка He-β среди расчётов до совместного подбора'),
    ('PQ3_Fr4_fit4_run_011', 'Лучший по He-α', 'наименьшая невязка He-α среди расчётов до совместного подбора'),
    ('PQ3_Fr4_fit4_run_028', 'Лучший по сумме (из готовых)', 'наименьшая сумма RMS% He-α + He-β среди расчётов до совместного подбора'),
]
EXTRA = sys.argv[1:]          # more runs: name=title=why


def table():
    rows = {}
    for line in open(os.path.join(HERE, 'Hea_compare', 'hea_table.txt'), encoding='utf-8'):
        p = line.split()
        if not p or p[0].startswith('#') or p[0] == 'run':
            continue
        rows[p[0]] = dict(Te=float(p[1]), ne=float(p[2]), R=float(p[3]), nkr=p[4],
                          a_rms=float(p[6]), a_pct=float(p[7]), a_area=float(p[8]), a_peak=float(p[9]),
                          a_k=float(p[10]), b_rms=float(p[12]), b_pct=float(p[13]), b_area=float(p[14]),
                          b_k=float(p[15]))
    for r in rows.values():
        r['sum'] = r['a_pct'] + r['b_pct']
    return rows


def shift_src(name):
    """'PQ3_Fr4_fitS3_run_039+shift': results of the fit's own run (model shifted as in its settings)"""
    fit, run = name[:-len('+shift')].rsplit('_run_', 1)
    return os.path.join(HERE, fit, 'run_' + run, 'results'), 'run_' + run


def shift_row(name, rows):
    """metrics from the run's own *_vs_* files (shifted model at the experiment points)"""
    sys.path.insert(0, HERE)
    from hea_compare import metrics
    d, run = shift_src(name)
    r = dict(rows[name[:-len('+shift')]])
    for w in 'ab':
        m = metrics(os.path.join(d, '%s_vs_%s.dat' % (run, os.path.splitext(EXP[w])[0])))
        for k in ('rms', 'pct', 'area', 'k'):
            r[w + '_' + k] = m[k]
    r['sum'] = r['a_pct'] + r['b_pct']
    return r


def plots(name):
    for w in 'ab':
        out = os.path.join(SHEET, '%s_He%s' % (name, w))
        if name.endswith('+shift'):
            d, run = shift_src(name)
            src = os.path.join(d, '%s_vs_%s.dat' % (run, os.path.splitext(EXP[w])[0]))
        else:
            src = os.path.join(HERE, 'Hea_compare', name, 'results', '%s_LSF_%s.dat' % (name, LSF[w]))
        if not os.path.exists(out + '.svg'):
            subprocess.run([sys.executable, '-I', os.path.join(HERE, 'compare_exp.py'),
                            src, os.path.join(HERE, EXP[w]), out, ''], check=True, stdout=subprocess.DEVNULL)


def ranges(rows, key, near=0.1):
    best = min(r[key] for r in rows.values())
    sel = [r for r in rows.values() if r[key] <= best * (1 + near)]
    f = lambda k, fmt: '%s – %s' % (fmt % min(r[k] for r in sel), fmt % max(r[k] for r in sel))
    return best, len(sel), f('Te', '%.0f'), f('ne', '%.3g'), f('R', '%.1f')


def main():
    os.makedirs(SHEET, exist_ok=True)
    rows = table()
    rows_shift = {}
    cand = list(CAND) + [tuple(e.split('=', 2)) for e in EXTRA]
    for c in cand:
        if c[0].endswith('+shift'):
            rows_shift[c[0]] = shift_row(c[0], rows)
    for c in cand:
        plots(c[0])
    css = """
@page { size: 297mm 167mm; margin: 0 }
body { margin: 0; font-family: Arial, sans-serif; color: #222 }
.page { width: 297mm; height: 167mm; box-sizing: border-box; padding: 8mm 10mm; page-break-after: always; overflow: hidden }
h1 { font-size: 20pt; margin: 0 0 2mm 0 }
h2 { font-size: 15pt; margin: 0 0 1mm 0 }
.sub { font-size: 10.5pt; color: #555; margin-bottom: 3mm }
.plots { display: flex; gap: 4mm }
.plots div { flex: 1; text-align: center; font-weight: bold; font-size: 11pt }
.plots img { height: 86mm; width: auto; max-width: 100% }
table { border-collapse: collapse; font-size: 10pt; margin-top: 2mm }
td, th { border: 1px solid #bbb; padding: 0.7mm 2.2mm; text-align: right }
th { background: #eef2f6 }
td.l, th.l { text-align: left }
tr.hl td { background: #fff7d6 }
p, li { font-size: 10.5pt; margin: 1mm 0 }
"""
    H = ['<!DOCTYPE html><html lang="ru"><head><meta charset="utf-8"><title>PQ3 Fr4 He-a + He-b</title>'
         '<style>%s</style></head><body>' % css]
    # --- page 1: summary
    H.append('<div class="page"><h1>PQ3, кадр 4: He-α и He-β — модель Code2 против эксперимента</h1>'
             '<div class="sub">Свёртка с функциями разрешения (3 гауссианы), ×40000, без сдвига по энергии '
             '(кроме строк «сдвиг»: там модель сдвинута, как указано). '
             'RMS — корень из среднего квадрата разности модель − эксперимент в точках эксперимента; '
             '% — от среднего эксперимента; площадь — модель/эксперимент; k — множитель, '
             'лучше всего совмещающий модель с экспериментом (1 = нормировка верна).</div>')
    H.append('<table><tr><th class="l">вариант</th><th>Te, eV</th><th>ne, cm⁻³</th><th>R, мкм</th><th>N_Kr, %</th>'
             '<th>He-α RMS, %</th><th>площадь</th><th>k</th><th>He-β RMS, %</th><th>площадь</th><th>k</th>'
             '<th>сумма RMS, %</th></tr>')
    for name, title, why in cand:
        r = rows_shift.get(name) or rows[name]
        H.append('<tr><td class="l">%s</td><td>%.0f</td><td>%.3g</td><td>%.1f</td><td>%s</td>'
                 '<td>%.1f</td><td>%.2f</td><td>%.2f</td><td>%.1f</td><td>%.2f</td><td>%.2f</td><td>%.1f</td></tr>'
                 % (html.escape(title), r['Te'], r['ne'], r['R'], r['nkr'], r['a_pct'], r['a_area'], r['a_k'],
                    r['b_pct'], r['b_area'], r['b_k'], r['sum']))
    H.append('</table>')
    H.append('<h2 style="margin-top:5mm">Границы параметров: расчёты в пределах 10 % от лучшего</h2>'
             '<table><tr><th class="l">критерий</th><th>лучшее, %</th><th>расчётов</th>'
             '<th>Te, eV</th><th>ne, cm⁻³</th><th>R, мкм</th></tr>')
    for key, lab in (('b_pct', 'He-β RMS'), ('a_pct', 'He-α RMS'), ('sum', 'сумма He-α + He-β')):
        best, n, te, ne, R = ranges(rows, key)
        H.append('<tr><td class="l">%s</td><td>%.1f</td><td>%d</td><td>%s</td><td>%s</td><td>%s</td></tr>'
                 % (lab, best, n, te, ne, R))
    H.append('</table><p>Всего %d расчётов Code2: фит слайда 9 и подборы по He-β (пределы Te 2.8–5.7 keV, '
             'ne 1.3–3.5e24, R 44–60 мкм)%s. Границы зависят от того, какие точки посчитаны: подборы '
             'сгущают расчёты около своего минимума.</p></div>'
             % (len(rows), ' и совместные подборы по He-α + He-β (R 44–60 и R 20–47.5 мкм, R = 40, 35, 30, 25 мкм, '
                          'со сдвигом модели 3/3 и 2.5/6 эВ; здесь все расчёты без сдвига)' if any('fitS3' in k for k in rows) else ''))
    # --- one page per candidate
    for name, title, why in cand:
        r = rows_shift.get(name) or rows[name]
        H.append('<div class="page"><h1>%s</h1><div class="sub">%s. Te = %.0f eV, ne = %.3g cm⁻³, '
                 'R = %.1f мкм, N_Kr = %s %%. Расчёт: %s</div>'
                 % (html.escape(title), html.escape(why), r['Te'], r['ne'], r['R'], r['nkr'], name))
        H.append('<div class="plots"><div>He-α<img src="%s_Hea.svg"></div><div>He-β<img src="%s_Heb.svg"></div></div>'
                 % (name, name))
        H.append('<table><tr><th class="l"></th><th>RMS, J/keV/sr/ns</th><th>RMS, %%</th><th>площадь</th>'
                 '<th>k</th></tr>'
                 '<tr><td class="l">He-α</td><td>%.2f</td><td>%.1f</td><td>%.3f</td><td>%.3f</td></tr>'
                 '<tr><td class="l">He-β</td><td>%.3f</td><td>%.1f</td><td>%.3f</td><td>%.3f</td></tr>'
                 '<tr><td class="l">сумма RMS%%</td><td></td><td>%.1f</td><td></td><td></td></tr></table></div>'
                 % (r['a_rms'], r['a_pct'], r['a_area'], r['a_k'], r['b_rms'], r['b_pct'], r['b_area'],
                    r['b_k'], r['sum']))
    H.append('</body></html>')
    out = os.path.join(SHEET, 'PQ3_Fr4_Hea_Heb.html')
    open(out, 'w', encoding='utf-8').write('\n'.join(H))
    print(out)


if __name__ == '__main__':
    main()
