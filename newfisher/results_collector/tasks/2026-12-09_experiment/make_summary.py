r"""Short summary PDF of the PQ3 Fr4 fits (for the head of the group).

usage: python -I make_summary.py   (after make_sheet.py: uses its SVG plots and hea_table.txt)
Writes Hea_Heb_sheet\PQ3_Fr4_summary.html; print it to PDF with Edge.
"""
import os, sys

HERE = os.path.dirname(os.path.abspath(__file__))
SHEET = os.path.join(HERE, 'Hea_Heb_sheet')
sys.path.insert(0, HERE)
from make_sheet import table, shift_row   # noqa: E402

ROWS = [   # run, label
    ('PQ3_Fr4_single', 'Фит слайда 9 (вручную)'),
    ('PQ3_Fr4_fit4_run_029', 'Подбор только по He-β'),
    ('PQ3_Fr4_fit5_run_036', 'Совместный подбор He-α + He-β, R 44–60 мкм'),
    ('PQ3_Fr4_fit6_run_035', 'Совместный подбор, R ≤ 47.5 мкм'),
    ('PQ3_Fr4_fitS25_6_run_049+shift', 'Совместный подбор, модель сдвинута на 2.5 / 6 эВ'),
]
RSCAN = ['PQ3_Fr4_fitR25_run_023', 'PQ3_Fr4_fitR30_run_024', 'PQ3_Fr4_fitR35_run_023',
         'PQ3_Fr4_fitR40_run_020', 'PQ3_Fr4_fit6_run_035', 'PQ3_Fr4_fit5_run_036']


def chart(pts, key, ylab, ref=None):
    """small SVG: y(key) vs R; ref = (label, function of R) drawn dashed"""
    W, H, L, Rm, T, B = 480, 300, 60, 15, 15, 45
    xs = [p['R'] for p in pts]; ys = [p[key] for p in pts]
    x0, x1 = 20, 60
    ymax = max(ys) * 1.15; ymin = 0
    X = lambda x: L + (x - x0) / (x1 - x0) * (W - L - Rm)
    Y = lambda y: H - B - (y - ymin) / (ymax - ymin) * (H - T - B)
    s = ['<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d" font-family="Arial" font-size="12">' % (W, H)]
    step = 20 if key == 'sum' else 1
    v = 0
    while v <= ymax:
        s.append('<line x1="%d" x2="%d" y1="%.1f" y2="%.1f" stroke="#ddd"/>' % (L, W - Rm, Y(v), Y(v)))
        s.append('<text x="%d" y="%.1f" text-anchor="end">%g</text>' % (L - 5, Y(v) + 4, v))
        v += step
    for x in range(20, 61, 10):
        s.append('<line y1="%d" y2="%d" x1="%.1f" x2="%.1f" stroke="#ddd"/>' % (T, H - B, X(x), X(x)))
        s.append('<text x="%.1f" y="%d" text-anchor="middle">%d</text>' % (X(x), H - B + 16, x))
    s.append('<line y1="%d" y2="%d" x1="%.1f" x2="%.1f" stroke="#c33" stroke-dasharray="4,3"/>'
             % (T, H - B, X(47.5), X(47.5)))
    s.append('<text x="%.1f" y="%d" fill="#c33" text-anchor="end">предел эксперимента 47.5</text>' % (X(47.5) - 4, T + 12))
    s.append('<rect x="%d" y="%d" width="%d" height="%d" fill="none" stroke="black"/>' % (L, T, W - L - Rm, H - T - B))
    s.append('<text x="%d" y="%d" text-anchor="middle">R, мкм</text>' % ((L + W - Rm) / 2, H - 8))
    s.append('<text transform="translate(16,%d) rotate(-90)" text-anchor="middle">%s</text>' % ((T + H - B) / 2, ylab))
    if ref:
        rr = [20 + i * 0.5 for i in range(81)]
        s.append('<polyline fill="none" stroke="#1f77b4" stroke-dasharray="6,4" points="%s"/>'
                 % ' '.join('%.1f,%.1f' % (X(r), Y(ref[1](r))) for r in rr if ref[1](r) <= ymax))
        s.append('<text x="%d" y="%d" fill="#1f77b4">%s</text>' % (X(50), Y(ref[1](50)) + 42, ref[0]))
    s.append('<polyline fill="none" stroke="black" points="%s"/>'
             % ' '.join('%.1f,%.1f' % (X(x), Y(y)) for x, y in zip(xs, ys)))
    for x, y in zip(xs, ys):
        s.append('<circle cx="%.1f" cy="%.1f" r="4" fill="black"/>' % (X(x), Y(y)))
    s.append('</svg>')
    return '\n'.join(s)


def main():
    rows = table()
    for name, _ in ROWS:
        if name.endswith('+shift'):
            rows[name] = shift_row(name, rows)
    css = """
@page { size: 297mm 167mm; margin: 0 }
body { margin: 0; font-family: Arial, sans-serif; color: #222 }
.page { width: 297mm; height: 167mm; box-sizing: border-box; padding: 8mm 10mm; page-break-after: always; overflow: hidden }
h1 { font-size: 19pt; margin: 0 0 2mm 0 }
.sub { font-size: 10.5pt; color: #444; margin-bottom: 3mm }
.plots { display: flex; gap: 4mm }
.plots div { flex: 1; text-align: center; font-weight: bold; font-size: 11pt }
.plots img { height: 92mm; width: auto; max-width: 100% }
table { border-collapse: collapse; font-size: 10pt; margin-top: 2mm }
td, th { border: 1px solid #bbb; padding: 0.8mm 2.2mm; text-align: right }
th { background: #eef2f6 }
td.l, th.l { text-align: left }
p, li { font-size: 10.5pt; margin: 1mm 0 }
"""
    H = ['<!DOCTYPE html><html lang="ru"><head><meta charset="utf-8"><title>PQ3 Fr4: подбор Te, ne, R</title>'
         '<style>%s</style></head><body>' % css]
    H.append('<div class="page"><h1>PQ3, кадр 4: подбор Te, ne, R по спектрам He-α и He-β Kr</h1>'
             '<div class="sub">Модель Code2: однородная плазма D + Kr (nKr = 10⁻⁴·ne, TD = Te + 307 эВ). '
             'Спектр свёрнут с аппаратными функциями (3 гауссианы на линию) и сравнивается с экспериментом '
             'в его точках без подгоночного множителя: RMS разности в % от среднего эксперимента '
             '(He-α 12.85–13.30 keV, He-β 15.05–15.60 keV). Совместный подбор минимизирует сумму RMS% двух линий '
             '(симплекс Нелдера–Мида, ~5 мин на расчёт Code2). Всего 416 расчётов. '
             'k — множитель, лучше всего совмещающий модель с экспериментом; N_Kr — доля от 2.39·10¹⁴ атомов Kr.</div>')
    H.append('<table><tr><th class="l">вариант</th><th>Te, keV</th><th>ne, cm⁻³</th><th>R, мкм</th><th>N_Kr, %</th>'
             '<th>He-α RMS, %</th><th>k</th><th>He-β RMS, %</th><th>k</th><th>сумма, %</th></tr>')
    for name, lab in ROWS:
        r = rows[name]
        H.append('<tr><td class="l">%s</td><td>%.2f</td><td>%.2e</td><td>%.1f</td><td>%s</td>'
                 '<td>%.1f</td><td>%.2f</td><td>%.1f</td><td>%.2f</td><td>%.1f</td></tr>'
                 % (lab, r['Te'] / 1000, r['ne'], r['R'], r['nkr'], r['a_pct'], r['a_k'], r['b_pct'], r['b_k'], r['sum']))
    H.append('</table><ul style="margin-top:3mm">'
             '<li>По одной He-β параметры определяются плохо: в пределах 10 % от лучшей невязки Te 2.8–5.2 keV. '
             'Совместный подбор сужает это до Te 2.96–3.51 keV, ne (1.84–2.19)·10²⁴, R 52–57 мкм.</li>'
             '<li>Лучшая точка, R = 55 мкм, выше экспериментального предела 47.5 мкм. При R = 47.5 мкм согласие почти '
             'такое же (65.6 % против 64.5 %) за счёт большей плотности: Te 3.15 keV, ne 2.6·10²⁴ '
             '(в пределах 10 %: Te 2.96–3.66 keV, ne (2.1–2.8)·10²⁴).</li>'
             '<li>Модель лежит ниже эксперимента по энергии на ~2.5 эВ (He-α) и ~6 эВ (He-β). Сдвиг уменьшает сумму '
             'невязок на ~10 пунктов, но параметры почти не меняет.</li></ul></div>')
    for name, title, why in (
            ('PQ3_Fr4_fit5_run_036', 'Лучший совместный подбор: Te 3.23 keV, ne 1.97·10²⁴, R 55.1 мкм',
             'He-α RMS 36.4 %, He-β 28.1 %; без сдвига по энергии. Чёрное — эксперимент, красное — модель после свёртки.'),
            ('PQ3_Fr4_fit6_run_035', 'При экспериментальном пределе R = 47.5 мкм: Te 3.15 keV, ne 2.57·10²⁴',
             'He-α RMS 36.8 %, He-β 28.9 %; без сдвига по энергии.')):
        H.append('<div class="page"><h1>%s</h1><div class="sub">%s</div>'
                 '<div class="plots"><div>He-α<img src="%s_Hea.svg"></div><div>He-β<img src="%s_Heb.svg"></div></div></div>'
                 % (title, why, name, name))
    pts = sorted((rows[n] for n in RSCAN), key=lambda p: p['R'])
    for p in pts:
        p['ne24'] = p['ne'] / 1e24
    c = pts[-1]
    ref = ('ne²R³ = const', lambda R: c['ne24'] * (c['R'] / R) ** 1.5)
    H.append('<div class="page"><h1>Подбор Te и ne при фиксированном R</h1>'
             '<div class="sub">При каждом R подбирались Te и ne (пределы Te 2.8–8 keV, ne 1.3–8·10²⁴, не достигнуты). '
             'Точки 47.5 и 55.1 мкм — совместные подборы с R ≤ 47.5 и R 44–60.</div>'
             '<div class="plots"><div>Сумма RMS%% He-α + He-β%s</div><div>ne, 10²⁴ cm⁻³%s</div></div>'
             % (chart(pts, 'sum', 'сумма RMS, %'), chart(pts, 'ne24', 'ne, 10²⁴ cm⁻³', ref)))
    H.append('<table><tr><th>R, мкм</th>%s</tr><tr><th>Te, keV</th>%s</tr><tr><th>ne, 10²⁴ cm⁻³</th>%s</tr>'
             '<tr><th>He-α RMS, %% / k</th>%s</tr><tr><th>He-β RMS, %% / k</th>%s</tr></table>'
             % (''.join('<td>%.1f</td>' % p['R'] for p in pts), ''.join('<td>%.2f</td>' % (p['Te'] / 1000) for p in pts),
                ''.join('<td>%.2f</td>' % p['ne24'] for p in pts),
                ''.join('<td>%.1f / %.2f</td>' % (p['a_pct'], p['a_k']) for p in pts),
                ''.join('<td>%.1f / %.2f</td>' % (p['b_pct'], p['b_k']) for p in pts)))
    H.append('<p>Меньший R подбор компенсирует плотностью почти по закону ne²R³ = const (постоянная мера эмиссии), '
             'Te растёт слабо. При этом He-α модели становится слабее эксперимента (k до 1.31 при R 25 мкм), '
             'а He-β остаётся близкой (k ≈ 0.9). Поэтому с уменьшением R согласие монотонно ухудшается.</p></div>')
    H.append('</body></html>')
    out = os.path.join(SHEET, 'PQ3_Fr4_summary.html')
    open(out, 'w', encoding='utf-8').write('\n'.join(H))
    print(out)


if __name__ == '__main__':
    main()
