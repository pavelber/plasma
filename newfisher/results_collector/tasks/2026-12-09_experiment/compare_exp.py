"""Compare Code2 He-b convolution (CollectResults _LSF_ file) with the experiment.

usage: python -I compare_exp.py <lsf.dat> <experiment.txt> <out_prefix> [title]
  lsf.dat        results\\<run>_LSF_15.05-15.6.dat  (hvKeV YieFr1xK conv_in conv_all)
  experiment.txt two columns: keV, J/keV/sr/ns
Writes <out_prefix>.csv (experiment grid + model interpolated) and <out_prefix>.svg.
"""
import sys, math


def read_cols(path):
    rows = []
    for line in open(path, encoding='utf-8', errors='replace'):
        p = line.split()
        try:
            rows.append([float(x) for x in p])
        except ValueError:
            continue
    return [r for r in rows if r]


def interp(xs, ys, x):
    if x <= xs[0]:
        return ys[0]
    if x >= xs[-1]:
        return ys[-1]
    lo, hi = 0, len(xs) - 1
    while hi - lo > 1:
        m = (lo + hi) // 2
        if xs[m] <= x:
            lo = m
        else:
            hi = m
    t = (x - xs[lo]) / (xs[hi] - xs[lo])
    return ys[lo] + t * (ys[hi] - ys[lo])


def trap(xs, ys):
    return sum((xs[i + 1] - xs[i]) * (ys[i + 1] + ys[i]) / 2 for i in range(len(xs) - 1))


def peak(xs, ys, a, b):
    best = max((y, x) for x, y in zip(xs, ys) if a <= x <= b)
    return best[1], best[0]


def main():
    lsf, expf, out = sys.argv[1], sys.argv[2], sys.argv[3]
    title = sys.argv[4] if len(sys.argv) > 4 else ''
    m = read_cols(lsf)
    mx = [r[0] for r in m]
    raw = [r[1] for r in m]
    cin = [r[2] for r in m]
    call = [r[3] for r in m]
    e = read_cols(expf)
    ex = [r[0] for r in e]
    ey = [r[1] for r in e]

    a, b = max(ex[0], mx[0]), min(ex[-1], mx[-1])
    sel = [i for i, x in enumerate(ex) if a <= x <= b]
    xs = [ex[i] for i in sel]
    yexp = [ey[i] for i in sel]
    yin = [interp(mx, cin, x) for x in xs]
    yall = [interp(mx, call, x) for x in xs]

    with open(out + '.csv', 'w', encoding='utf-8') as f:
        f.write('hvKeV\texperiment\tconv_in\tconv_all\n')
        for x, y1, y2, y3 in zip(xs, yexp, yin, yall):
            f.write('%.5f\t%.5f\t%.5f\t%.5f\n' % (x, y1, y2, y3))

    if not (xs[0] < 15.15 and xs[-1] > 15.47):      # not the He-b window: RMS and area only
        for name, ym in (('conv_in', yin), ('conv_all', yall)):
            rms = math.sqrt(sum((p - q) ** 2 for p, q in zip(yexp, ym)) / len(xs))
            print('%-8s area model/exp %.3f | rms %.3f' % (name, trap(xs, ym) / trap(xs, yexp), rms))
    heb = xs[0] < 15.15 and xs[-1] > 15.47
    stats = []
    for name, ym in (('conv_in', yin), ('conv_all', yall)) if heb else ():
        ae, am = trap(xs, yexp), trap(xs, ym)
        pe, pm = peak(xs, yexp, 15.40, 15.47), peak(xs, ym, 15.40, 15.47)
        se, sm = peak(xs, yexp, 15.25, 15.33), peak(xs, ym, 15.25, 15.33)
        rms = math.sqrt(sum((p - q) ** 2 for p, q in zip(yexp, ym)) / len(xs))
        lo = [(p, q) for x, p, q in zip(xs, yexp, ym) if x < 15.15]
        cont = (sum(p for p, q in lo) / len(lo), sum(q for p, q in lo) / len(lo))
        stats.append((name, ae, am, pe, pm, se, sm, rms, cont))

    for s in stats:
        print('%-8s area exp %.4f model %.4f (model/exp %.3f) | He-b peak exp %.2f @ %.4f, model %.2f @ %.4f'
              ' | satellites 15.25-15.33 exp %.2f @ %.4f, model %.2f @ %.4f | cont<15.15 exp %.2f model %.2f | rms %.3f'
              % (s[0], s[1], s[2], s[2] / s[1], s[3][1], s[3][0], s[4][1], s[4][0],
                 s[5][1], s[5][0], s[6][1], s[6][0], s[8][0], s[8][1], s[7]))

    # --- SVG ---
    W, H, L, R, T, B = 900, 600, 80, 30, 50, 70
    x0, x1 = (15.05, 15.61) if heb else (math.floor(min(ex) * 20) / 20, math.ceil(max(ex) * 20) / 20)
    ymax = max(max(yexp), max(yin), max(yall)) * 1.1
    ystep = 2 if ymax <= 20 else 10 if ymax <= 100 else 20
    ymax = math.ceil(ymax / ystep) * ystep
    X = lambda x: L + (x - x0) / (x1 - x0) * (W - L - R)
    Y = lambda y: H - B - y / ymax * (H - T - B)

    def path(xx, yy, color, width, dash=''):
        pts = ' '.join('%.1f,%.1f' % (X(x), Y(y)) for x, y in zip(xx, yy) if x0 <= x <= x1)
        d = ' stroke-dasharray="%s"' % dash if dash else ''
        return '<polyline fill="none" stroke="%s" stroke-width="%s"%s points="%s"/>' % (color, width, d, pts)

    s = ['<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d" font-family="Arial" font-size="14">' % (W, H),
         '<rect width="100%" height="100%" fill="white"/>']
    for i in range(0, int(ymax) + 1, ystep if ymax > 8 else 1):
        s.append('<line x1="%d" x2="%d" y1="%.1f" y2="%.1f" stroke="#ddd"/>' % (L, W - R, Y(i), Y(i)))
        s.append('<text x="%d" y="%.1f" text-anchor="end">%d</text>' % (L - 6, Y(i) + 5, i))
    xt = 15.1 if heb else math.ceil(x0 * 20) / 20
    while xt <= x1 + 1e-9:
        s.append('<line y1="%d" y2="%d" x1="%.1f" x2="%.1f" stroke="#ddd"/>' % (T, H - B, X(xt), X(xt)))
        s.append('<text x="%.1f" y="%d" text-anchor="middle">%.*f</text>' % (X(xt), H - B + 20, 1 if heb else 2, xt))
        xt += 0.1 if heb else 0.05
    s.append('<rect x="%d" y="%d" width="%d" height="%d" fill="none" stroke="black"/>' % (L, T, W - L - R, H - T - B))
    s.append('<text x="%d" y="%d" text-anchor="middle">Photon energy (keV)</text>' % ((L + W - R) / 2, H - 25))
    s.append('<text transform="translate(22,%d) rotate(-90)" text-anchor="middle">J/keV/sr/ns</text>' % ((T + H - B) / 2))
    s.append('<text x="%d" y="30" font-size="16" font-weight="bold">%s</text>' % (L, title))
    s.append(path(ex, ey, 'black', 1.6))
    s.append(path(mx, call, 'red', 2))
    s.append(path(mx, cin, '#1f77b4', 1.5, '6,4'))
    ly = T + 20
    for col, lab, dash in (('black', 'experiment', ''), ('red', 'conv_all (CollectResults)', ''),
                           ('#1f77b4', 'conv_in (CollectResults)', '6,4')):
        d = ' stroke-dasharray="%s"' % dash if dash else ''
        s.append('<line x1="%d" x2="%d" y1="%d" y2="%d" stroke="%s" stroke-width="2"%s/>' % (L + 15, L + 50, ly, ly, col, d))
        s.append('<text x="%d" y="%d">%s</text>' % (L + 56, ly + 5, lab))
        ly += 20
    s.append('</svg>')
    open(out + '.svg', 'w', encoding='utf-8').write('\n'.join(s))


main()
