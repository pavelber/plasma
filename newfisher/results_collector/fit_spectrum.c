/* FitSpectrum: fits Code2 plasma parameters (Te, ne, R of the core) to an
   experimental spectrum by the Nelder-Mead simplex method.

   The folder of FitSpectrum.exe is the template: Code2 inputs (*.inp), the
   Code2 exe, CollectResults.exe, settings.txt (with an lsf line), the
   experiment (*experiment*.txt) and fit.txt (parameter bounds).
   For every trial point the program makes a subfolder run_NNN, links the
   inputs there, writes Params2.inp with the trial Te/ne/R, runs Code2 and
   then CollectResults.exe in that folder, and reads the residual
   (convolved model conv_all - experiment) from results\*_vs_*.dat.

   Results: fit_log.txt (journal: every step, parameters, residual, simplex
   state, stop reason; also all messages, since the exe is started by double
   click), fit_runs.txt (table, one line per run, also used to resume),
   fit_result.txt (best point, near-optimal ranges), fit_best_vs.dat.

   Build: mingw32-make (see Makefile). */

#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>
#include <ctype.h>
#include <stdarg.h>
#include <math.h>

#define NTP    10
#define NPAR   3
#define MAXRUN 1000
#define MAXVS 4      /* experiments compared at once */
#define UGRID  1000.0          /* trial points are rounded to 1/1000 of each range */
#define BAD    1e30

static const char *PAR_NAME[NPAR] = {"Te", "ne", "R"};
static const char *PAR_UNIT[NPAR] = {"eV", "cm-3", "mcm"};

static wchar_t base[MAX_PATH];
static FILE *flog;              /* fit_runs.txt: table */
static FILE *fjour;             /* fit_log.txt: journal */

/* every message goes to the console window and to fit_log.txt */
static void con(const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt); vprintf(fmt, ap); va_end(ap);
    fflush(stdout);
    if (fjour) { va_start(ap, fmt); vfprintf(fjour, fmt, ap); va_end(ap); fflush(fjour); }
}

static const char *now_str(void)
{
    static char b[48];
    SYSTEMTIME t; GetLocalTime(&t);
    snprintf(b, sizeof b, "%04d-%02d-%02d %02d:%02d:%02d", t.wYear, t.wMonth, t.wDay,
             t.wHour, t.wMinute, t.wSecond);
    return b;
}

static char *utf8(const wchar_t *w)
{
    static char buf[4][1024]; static int k;
    char *b = buf[k++ & 3];
    WideCharToMultiByte(CP_UTF8, 0, w, -1, b, sizeof buf[0], NULL, NULL);
    return b;
}

static int own_console(void)
{
    DWORD pids[4];
    return GetConsoleProcessList(pids, 4) <= 1;
}

static void finish(int code)
{
    if (flog) fclose(flog);
    if (fjour) { fprintf(fjour, "\n%s  end\n\n", now_str()); fclose(fjour); fjour = NULL; }
    if (own_console()) { printf("\nPress Enter to close..."); fflush(stdout); getchar(); }
    exit(code);
}

static int file_exists(const wchar_t *p)
{
    DWORD a = GetFileAttributesW(p);
    return a != INVALID_FILE_ATTRIBUTES && !(a & FILE_ATTRIBUTE_DIRECTORY);
}

/* ------------------------------------------------------------- text file */

typedef struct { char **line; char **eol; int n; } Text;

static int read_text(const wchar_t *path, Text *T)
{
    T->n = 0; T->line = NULL; T->eol = NULL;
    FILE *f = _wfopen(path, L"rb");
    if (!f) return 0;
    fseek(f, 0, SEEK_END); long sz = ftell(f); fseek(f, 0, SEEK_SET);
    char *buf = malloc((size_t)sz + 1);
    size_t got = fread(buf, 1, (size_t)sz, f);
    fclose(f);
    buf[got] = 0;
    int cap = 64;
    T->line = malloc(cap * sizeof *T->line);
    T->eol = malloc(cap * sizeof *T->eol);
    char *p = buf;
    while (*p) {
        char *q = strchr(p, '\n');
        size_t len = q ? (size_t)(q - p) : strlen(p);
        int cr = len > 0 && p[len - 1] == '\r';
        if (T->n == cap) {
            cap *= 2;
            T->line = realloc(T->line, cap * sizeof *T->line);
            T->eol = realloc(T->eol, cap * sizeof *T->eol);
        }
        T->line[T->n] = malloc(len + 1);
        memcpy(T->line[T->n], p, len - cr); T->line[T->n][len - cr] = 0;
        T->eol[T->n] = q ? (cr ? "\r\n" : "\n") : "";
        T->n++;
        if (!q) break;
        p = q + 1;
    }
    free(buf);
    return 1;
}

/* ------------------------------------------------ Params2.inp data lines */

static int is_sep(char c) { return c == ' ' || c == '\t' || c == ','; }

/* Leading numbers of a line ("1.0d20,  2.0e4  3000." ...), as in
   CollectResults. Returns their count; *comment = text after them. */
static int parse_row(const char *s, double *v, int maxn, const char **comment)
{
    const char *p = s;
    int n = 0;
    for (;;) {
        while (*p && is_sep(*p)) p++;
        if (!*p) break;
        const char *q = p;
        while (*q && !is_sep(*q)) q++;
        size_t len = (size_t)(q - p);
        char tok[64];
        if (len == 0 || len >= sizeof tok) break;
        memcpy(tok, p, len); tok[len] = 0;
        for (char *t = tok; *t; t++) if (*t == 'd' || *t == 'D') *t = 'e';
        char *end;
        double x = strtod(tok, &end);
        if (end == tok || *end != 0 || !(isdigit((unsigned char)tok[0]) ||
            ((tok[0] == '-' || tok[0] == '+' || tok[0] == '.') &&
             (isdigit((unsigned char)tok[1]) || tok[1] == '.'))))
            break;
        if (n < maxn) v[n] = x;
        n++;
        p = q;
    }
    while (*p && is_sep(*p)) p++;
    if (comment) *comment = p;
    return n;
}

static const char *stristr(const char *h, const char *n)
{
    size_t ln = strlen(n);
    for (; *h; h++) if (_strnicmp(h, n, ln) == 0) return h;
    return NULL;
}

/* Rows with >= 10 numbers after the 7 header data lines, in order:
   0 t, 1 Nbs, 2 R1, 3 R2, 4 R3, 5.. ni (zone BS/core/capsule x 4 elements),
   17.. Te (3 zones), 20.. TD or u3D (3 zones), ... (same rule as CollectResults) */
typedef struct {
    Text T;
    int full[64], nfull;
    int kr, d;                 /* element index of Kr and D */
    int td;                    /* 1: TD [eV] lines, 0: u3D (not changed) */
    double R2, R3;             /* template t1 values */
} Template;

static int element_is(const char *comment, const char *name)
{
    const char *p = stristr(comment, " of ");
    if (!p) return 0;
    p += 4;
    while (*p == ' ') p++;
    size_t l = strlen(name);
    return _strnicmp(p, name, l) == 0 && (is_sep(p[l]) || !p[l] || p[l] == '.');
}

static int load_template(const wchar_t *path, Template *P, char *err, size_t esz)
{
    if (!read_text(path, &P->T)) { snprintf(err, esz, "cannot read Params2.inp"); return 0; }
    int ndata = 0;
    P->nfull = 0;
    for (int i = 0; i < P->T.n && P->nfull < 64; i++) {
        double v[64];
        int n = parse_row(P->T.line[i], v, 64, NULL);
        if (n == 0) continue;
        ndata++;
        if (ndata <= 7) continue;
        if (n >= NTP) P->full[P->nfull++] = i;
        else if (P->nfull >= 23) break;
    }
    if (P->nfull < 23) {
        snprintf(err, esz, "Params2.inp: found %d lines with 10 numbers, need 23", P->nfull);
        return 0;
    }
    P->kr = 0; P->d = 3;
    for (int e = 0; e < 4; e++) {
        const char *c;
        double v[64];
        parse_row(P->T.line[P->full[5 + e]], v, 64, &c);
        if (element_is(c, "Kr")) P->kr = e;
        if (element_is(c, "D")) P->d = e;
    }
    {
        const char *c; double v[64];
        parse_row(P->T.line[P->full[20]], v, 64, &c);
        P->td = 1;
        if (stristr(c, "u3D")) P->td = 0;
        else if (!stristr(c, "Doppler") && !stristr(c, "TD")) {
            int ln = P->full[20];
            for (int i = ln - 1; i >= 0 && i >= ln - 3; i--) {
                if (stristr(P->T.line[i], "u3D")) { P->td = 0; break; }
                if (stristr(P->T.line[i], "Doppler")) break;
            }
        }
    }
    double v[64];
    parse_row(P->T.line[P->full[3]], v, 64, NULL); P->R2 = v[0];
    parse_row(P->T.line[P->full[4]], v, 64, NULL); P->R3 = v[0];
    return 1;
}

static void set_row(Template *P, char **out, int row, double x)
{
    const char *c; double v[64];
    int i = P->full[row];
    parse_row(P->T.line[i], v, 64, &c);
    char buf[1024], num[32];
    snprintf(num, sizeof num, "%.7g", x);
    buf[0] = 0;
    for (int k = 0; k < NTP; k++) {
        strcat(buf, " ");
        strcat(buf, num);
        if (k < NTP - 1) strcat(buf, ",");
    }
    strcat(buf, "  ");
    strncat(buf, c, sizeof buf - strlen(buf) - 1);
    free(out[i]);
    out[i] = _strdup(buf);
}

/* ------------------------------------------------------------- fit.txt */

typedef struct {
    double lo[NPAR], hi[NPAR];
    int have[NPAR];
    double kr_ratio, kr_max, td_add, near_frac;
    int max_runs;
    double x0[NPAR]; int have_x0;
    wchar_t code2[MAX_PATH];
} Fit;

static const char *FIT_TEMPLATE =
"# FitSpectrum: parameter bounds (Nelder-Mead fit of Code2 to the experiment)\n"
"# name = min max ; min = max fixes the parameter\n"
"Te = 4200 5700        # eV, Te of core and BS\n"
"ne = 1.3e24 1.8e24    # cm-3, D density of core and BS (nD = ne)\n"
"R  = 44 46            # mcm, core radius (R3 of capsule scales with it)\n"
"kr_ratio = 1e-4       # nKr = ne * kr_ratio\n"
"kr_max_atoms = 2.39e14  # Kr atoms available: N_Kr% = nKr*V/kr_max_atoms*100, must be <= 100\n"
"td_add = 307          # TD = Te + td_add [eV] (only if Params2.inp has TD, not u3D)\n"
"max_runs = 45         # at most this many Code2 runs\n"
"# start = 3554 1.92e24 50   # Te ne R of the first point; default: centre of the ranges\n"
"near = 0.1            # fit_result.txt: runs with RMS <= (1+near)*best RMS\n"
"# code2 = Co2feb26_Generic_v3.exe   # default: the only other exe in this folder\n";

static void strip(char *s)
{
    char *h = strchr(s, '#'); if (h) *h = 0;
    size_t l = strlen(s);
    while (l && isspace((unsigned char)s[l - 1])) s[--l] = 0;
}

static int read_fit(const wchar_t *path, Fit *F, char *err, size_t esz)
{
    F->kr_ratio = 1e-4; F->kr_max = 2.39e14; F->td_add = 307; F->near_frac = 0.1;
    F->max_runs = 45; F->code2[0] = 0; F->have_x0 = 0;
    for (int j = 0; j < NPAR; j++) F->have[j] = 0;
    Text T;
    if (!read_text(path, &T)) {
        FILE *f = _wfopen(path, L"wb");
        if (f) { fputs(FIT_TEMPLATE, f); fclose(f); }
        snprintf(err, esz, "fit.txt not found: a template was written, check it and start again");
        return 0;
    }
    for (int i = 0; i < T.n; i++) {
        char s[512];
        strncpy(s, T.line[i], sizeof s - 1); s[sizeof s - 1] = 0;
        strip(s);
        char *p = s;
        while (isspace((unsigned char)*p)) p++;
        if (!*p) continue;
        char name[64]; int k = 0;
        while (*p && !isspace((unsigned char)*p) && *p != '=' && k < 63) name[k++] = *p++;
        name[k] = 0;
        while (isspace((unsigned char)*p) || *p == '=') p++;
        int j;
        for (j = 0; j < NPAR; j++) if (!_stricmp(name, PAR_NAME[j])) break;
        if (j < NPAR) {
            char *e;
            F->lo[j] = strtod(p, &e);
            if (e == p) { snprintf(err, esz, "fit.txt line %d: %s needs min max", i + 1, name); return 0; }
            p = e;
            F->hi[j] = strtod(p, &e);
            if (e == p) F->hi[j] = F->lo[j];
            if (F->lo[j] > F->hi[j]) { double t = F->lo[j]; F->lo[j] = F->hi[j]; F->hi[j] = t; }
            F->have[j] = 1;
        } else if (!_stricmp(name, "kr_ratio")) F->kr_ratio = atof(p);
        else if (!_stricmp(name, "kr_max_atoms")) F->kr_max = atof(p);
        else if (!_stricmp(name, "td_add")) F->td_add = atof(p);
        else if (!_stricmp(name, "near")) F->near_frac = atof(p);
        else if (!_stricmp(name, "max_runs")) F->max_runs = atoi(p);
        else if (!_stricmp(name, "start")) {
            for (int q = 0; q < NPAR; q++) {
                char *e;
                F->x0[q] = strtod(p, &e);
                if (e == p) { snprintf(err, esz, "fit.txt line %d: start needs Te ne R", i + 1); return 0; }
                p = e;
            }
            F->have_x0 = 1;
        }
        else if (!_stricmp(name, "code2")) MultiByteToWideChar(CP_UTF8, 0, p, -1, F->code2, MAX_PATH);
        else { snprintf(err, esz, "fit.txt line %d: unknown name \"%s\"", i + 1, name); return 0; }
    }
    for (int j = 0; j < NPAR; j++)
        if (!F->have[j]) { snprintf(err, esz, "fit.txt: no line for %s", PAR_NAME[j]); return 0; }
    if (F->have_x0)
        for (int j = 0; j < NPAR; j++)
            if (F->x0[j] < F->lo[j] || F->x0[j] > F->hi[j]) {
                snprintf(err, esz, "fit.txt: start %s = %g is outside %g .. %g", PAR_NAME[j], F->x0[j], F->lo[j], F->hi[j]);
                return 0;
            }
    if (F->max_runs < 1 || F->max_runs > MAXRUN) F->max_runs = 45;
    return 1;
}

/* ----------------------------------------------------------- one run */

typedef struct {
    int run;                   /* run number, 0 = not run (Kr limit) */
    double x[NPAR];            /* Te, ne, R */
    double nkr, nkr_pct;
    double rms, rms_pct, k, rms_k, area, dpeak;   /* with several experiments: rms = rms_pct =
                                                   sum of RMS% over them, the rest 0 */
    int ok;
    int nvs;                                       /* experiments compared (0 = loaded from log) */
    char vlab[MAXVS][64];
    double vrms[MAXVS], vpct[MAXVS], varea[MAXVS], vk[MAXVS], vdpk[MAXVS];
} Eval;

static Eval ev[MAXRUN * 2];
static int nev, nruns;
static Fit F;
static Template P;
static int nfree, freej[NPAR];

static DWORD run_proc(const wchar_t *exe, const wchar_t *cwd, const wchar_t *outfile)
{
    SECURITY_ATTRIBUTES sa = {sizeof sa, NULL, TRUE};
    HANDLE hin = CreateFileW(L"NUL", GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE, &sa, OPEN_EXISTING, 0, NULL);
    HANDLE hout = CreateFileW(outfile, GENERIC_WRITE, FILE_SHARE_READ, &sa, CREATE_ALWAYS, 0, NULL);
    STARTUPINFOW si; memset(&si, 0, sizeof si);
    si.cb = sizeof si;
    si.dwFlags = STARTF_USESTDHANDLES;
    si.hStdInput = hin; si.hStdOutput = hout; si.hStdError = hout;
    PROCESS_INFORMATION pi;
    wchar_t cmd[MAX_PATH * 2 + 4];
    swprintf(cmd, MAX_PATH * 2 + 4, L"\"%ls\"", exe);
    DWORD code = (DWORD)-1;
    if (CreateProcessW(exe, cmd, NULL, NULL, TRUE, 0, NULL, cwd, &si, &pi)) {
        WaitForSingleObject(pi.hProcess, INFINITE);
        GetExitCodeProcess(pi.hProcess, &code);
        CloseHandle(pi.hProcess); CloseHandle(pi.hThread);
    }
    if (hin != INVALID_HANDLE_VALUE) CloseHandle(hin);
    if (hout != INVALID_HANDLE_VALUE) CloseHandle(hout);
    return code;
}

/* hard link (no extra disk space), copy if that fails */
static int link_file(const wchar_t *dir, const wchar_t *name)
{
    wchar_t a[MAX_PATH * 2], b[MAX_PATH * 2];
    swprintf(a, MAX_PATH * 2, L"%ls\\%ls", base, name);
    swprintf(b, MAX_PATH * 2, L"%ls\\%ls", dir, name);
    if (file_exists(b)) DeleteFileW(b);
    if (CreateHardLinkW(b, a, NULL)) return 1;
    return CopyFileW(a, b, FALSE) != 0;
}

static int link_pattern(const wchar_t *dir, const wchar_t *pattern)
{
    wchar_t p[MAX_PATH * 2];
    swprintf(p, MAX_PATH * 2, L"%ls\\%ls", base, pattern);
    WIN32_FIND_DATAW fd;
    HANDLE h = FindFirstFileW(p, &fd);
    int n = 0;
    if (h == INVALID_HANDLE_VALUE) return 0;
    do {
        if (fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) continue;
        if (!_wcsicmp(fd.cFileName, L"Params2.inp")) continue;
        if (link_file(dir, fd.cFileName)) n++;
    } while (FindNextFileW(h, &fd));
    FindClose(h);
    return n;
}

/* one results\*_vs_*.dat: hvKeV experiment conv_in conv_all diff */
static int read_one(const wchar_t *found, Eval *E)
{
    Text T;
    if (!read_text(found, &T)) return 0;
    double s2 = 0, se = 0, sme = 0, smm = 0, ae = 0, am = 0;
    double pe = -1, pm = -1, xe = 0, xm = 0, px = 0, pex = 0, pmx = 0;
    int n = 0;
    for (int i = 0; i < T.n; i++) {
        double v[8];
        if (parse_row(T.line[i], v, 8, NULL) < 4) continue;
        double x = v[0], e = v[1], m = v[3];
        s2 += (m - e) * (m - e); se += e; sme += m * e; smm += m * m;
        if (n > 0) { ae += 0.5 * (e + pex) * (x - px); am += 0.5 * (m + pmx) * (x - px); }
        if (e > pe) { pe = e; xe = x; }
        if (m > pm) { pm = m; xm = x; }
        px = x; pex = e; pmx = m;
        n++;
    }
    if (n < 2 || smm <= 0) return 0;
    E->rms = sqrt(s2 / n);
    E->rms_pct = se > 0 ? 100 * E->rms / (se / n) : 0;
    E->k = sme / smm;
    double s2k = 0;
    for (int i = 0; i < T.n; i++) {
        double v[8];
        if (parse_row(T.line[i], v, 8, NULL) < 4) continue;
        s2k += (E->k * v[3] - v[1]) * (E->k * v[3] - v[1]);
    }
    E->rms_k = sqrt(s2k / n);
    E->area = ae > 0 ? am / ae : 0;
    E->dpeak = (xm - xe) * 1000;
    return 1;
}

/* all results\*_vs_*.dat of a run. One file: its RMS is the residual. Several (one per
   *experiment*.txt, e.g. He-a and He-b): the residual is the sum of their RMS in % of the
   mean experiment, so that lines of different intensity weigh equally. */
static int read_vs(const wchar_t *dir, Eval *E, wchar_t *found)
{
    wchar_t p[MAX_PATH * 2], f[MAX_PATH * 2];
    swprintf(p, MAX_PATH * 2, L"%ls\\results\\*_vs_*.dat", dir);
    WIN32_FIND_DATAW fd;
    HANDLE h = FindFirstFileW(p, &fd);
    E->nvs = 0;
    if (h == INVALID_HANDLE_VALUE) return 0;
    do {
        Eval one;
        swprintf(f, MAX_PATH * 2, L"%ls\\results\\%ls", dir, fd.cFileName);
        if (E->nvs >= MAXVS || !read_one(f, &one)) continue;
        if (E->nvs == 0) { wcscpy(found, f); *E = (Eval){ .run = E->run, .nkr = E->nkr, .nkr_pct = E->nkr_pct,
            .x = { E->x[0], E->x[1], E->x[2] }, .rms = one.rms, .rms_pct = one.rms_pct, .k = one.k,
            .rms_k = one.rms_k, .area = one.area, .dpeak = one.dpeak }; }
        int i = E->nvs++;
        const wchar_t *lab = wcsstr(fd.cFileName, L"_vs_");
        snprintf(E->vlab[i], sizeof E->vlab[i], "%s", utf8(lab ? lab + 4 : fd.cFileName));
        char *dot = strrchr(E->vlab[i], '.'); if (dot) *dot = 0;
        for (char *c = E->vlab[i]; *c; c++) if (*c == ' ') *c = '_';
        E->vrms[i] = one.rms; E->vpct[i] = one.rms_pct; E->varea[i] = one.area;
        E->vk[i] = one.k; E->vdpk[i] = one.dpeak;
    } while (FindNextFileW(h, &fd));
    FindClose(h);
    if (E->nvs > 1) {
        double sum = 0;
        for (int i = 0; i < E->nvs; i++) sum += E->vpct[i];
        E->rms = E->rms_pct = sum;
        E->k = E->rms_k = E->area = E->dpeak = 0;
    }
    return E->nvs > 0;
}

static double kr_atoms(const double *x)
{
    double r = x[2] * 1e-4;
    return x[1] * F.kr_ratio * 4.0 / 3.0 * M_PI * r * r * r;
}

static void log_line(FILE *f, const Eval *E)
{
    fprintf(f, "%5d  %10.6g  %11.6g  %10.6g  %11.4g  %7.2f  %9.3g  %7.1f  ",
            E->run, E->x[0], E->x[1], E->x[2], E->nkr, E->nkr_pct, F.kr_ratio, F.td_add);
    if (E->ok) {
        fprintf(f, "%10.5f  %7.2f  %7.4f  %10.5f  %7.4f  %7.2f  ok",
                E->rms, E->rms_pct, E->k, E->rms_k, E->area, E->dpeak);
        if (E->nvs > 1)
            for (int i = 0; i < E->nvs; i++)
                fprintf(f, "   %s RMS %.5f %.2f%% area %.4f", E->vlab[i], E->vrms[i], E->vpct[i], E->varea[i]);
        fputc('\n', f);
    }
    else fprintf(f, "%10s  %7s  %7s  %10s  %7s  %7s  %s\n", "-", "-", "-", "-", "-", "-",
                 E->run ? "failed" : "Kr>max");
    fflush(f);
}

static const char *LOG_HEAD =
"#  run       Te_eV       ne_cm3       R_mcm      nKr_cm3    NKr_%   kr_ratio  td_add"
"         RMS    RMS_%        k       RMS_k     area  dpeak_eV\n";

static int same_point(const double *a, const double *b)
{
    for (int j = 0; j < NPAR; j++)
        if (fabs(a[j] - b[j]) > 1e-9 * (fabs(b[j]) > 1 ? fabs(b[j]) : 1)) return 0;
    return 1;
}

/* physical value of a normalised coordinate (already rounded) */
static void to_phys(const double *u, double *x)
{
    for (int j = 0; j < NPAR; j++) x[j] = F.lo[j];
    for (int i = 0; i < nfree; i++) {
        int j = freej[i];
        x[j] = F.lo[j] + u[i] * (F.hi[j] - F.lo[j]);
        char b[32];
        snprintf(b, sizeof b, "%.6g", x[j]);
        x[j] = strtod(b, NULL);
    }
}

static const char *step = "";       /* Nelder-Mead step, for the journal */
static int best_i = -1;              /* index in ev[] of the best run so far */

static void par_str(char *b, size_t n, const double *x, double nkr, double pct)
{
    snprintf(b, n, "Te = %.1f eV, ne = %.5g cm-3, R = %.3f mcm  (nKr = %.4g, N_Kr = %.1f%%)",
             x[0], x[1], x[2], nkr, pct);
}

static void note_best(int i)
{
    if (!ev[i].ok) return;
    if (best_i < 0) { con("      best so far\n"); best_i = i; }
    else if (ev[i].rms < ev[best_i].rms) {
        con("      NEW BEST (before: %.5f, run_%03d)\n", ev[best_i].rms, ev[best_i].run);
        best_i = i;
    } else con("      best so far: %.5f (run_%03d)\n", ev[best_i].rms, ev[best_i].run);
}

static double evaluate(double *u)
{
    for (int i = 0; i < nfree; i++) {
        if (u[i] < 0) u[i] = 0;
        if (u[i] > 1) u[i] = 1;
        u[i] = floor(u[i] * UGRID + 0.5) / UGRID;
    }
    double x[NPAR];
    to_phys(u, x);
    char ps[256];
    for (int i = 0; i < nev; i++)
        if (same_point(ev[i].x, x)) {
            if (ev[i].ok)
                con("%s  [%s] the point of run_%03d again: RMS %.5f, not recomputed\n",
                    now_str(), step, ev[i].run, ev[i].rms);
            else con("%s  [%s] the point was already rejected (N_Kr > 100%%)\n", now_str(), step);
            return ev[i].ok ? ev[i].rms : BAD;
        }

    Eval *E = &ev[nev++];
    memset(E, 0, sizeof *E);
    for (int j = 0; j < NPAR; j++) E->x[j] = x[j];
    E->nkr = x[1] * F.kr_ratio;
    E->nkr_pct = 100 * kr_atoms(x) / F.kr_max;
    if (E->nkr_pct > 100) {
        par_str(ps, sizeof ps, x, E->nkr, E->nkr_pct);
        con("%s  [%s] %s\n      N_Kr > 100%% of %.3g atoms: not run, counted as very bad\n",
            now_str(), step, ps, F.kr_max);
        log_line(flog, E);
        return BAD;
    }
    if (nruns >= F.max_runs) {
        nev--;
        con("%s  [%s] max_runs = %d reached: no more Code2 runs\n", now_str(), step, F.max_runs);
        return BAD;
    }
    E->run = ++nruns;

    wchar_t dir[MAX_PATH * 2], p[MAX_PATH * 2], vs[MAX_PATH * 2];
    swprintf(dir, MAX_PATH * 2, L"%ls\\run_%03d", base, E->run);
    CreateDirectoryW(dir, NULL);
    /* clear old results of an interrupted run with this number */
    swprintf(p, MAX_PATH * 2, L"%ls\\Frames.dat", dir); DeleteFileW(p);
    swprintf(p, MAX_PATH * 2, L"%ls\\results\\*_vs_*.dat", dir);
    {
        WIN32_FIND_DATAW fd; HANDLE h = FindFirstFileW(p, &fd);
        if (h != INVALID_HANDLE_VALUE) {
            do {
                wchar_t q[MAX_PATH * 2];
                swprintf(q, MAX_PATH * 2, L"%ls\\results\\%ls", dir, fd.cFileName);
                DeleteFileW(q);
            } while (FindNextFileW(h, &fd));
            FindClose(h);
        }
    }
    link_pattern(dir, L"*.inp");
    link_pattern(dir, L"*experiment*.txt");
    link_file(dir, L"settings.txt");
    link_file(dir, L"CollectResults.exe");

    /* Params2.inp with the trial values in BS and core, all t-points */
    char **out = malloc(P.T.n * sizeof *out);
    for (int i = 0; i < P.T.n; i++) out[i] = _strdup(P.T.line[i]);
    set_row(&P, out, 3, x[2]);
    set_row(&P, out, 4, x[2] * P.R3 / P.R2);
    for (int z = 0; z < 2; z++) {
        set_row(&P, out, 5 + z * 4 + P.kr, E->nkr);
        set_row(&P, out, 5 + z * 4 + P.d, x[1]);
        set_row(&P, out, 17 + z, x[0]);
        if (P.td) set_row(&P, out, 20 + z, x[0] + F.td_add);
    }
    swprintf(p, MAX_PATH * 2, L"%ls\\Params2.inp", dir);
    FILE *f = _wfopen(p, L"wb");
    for (int i = 0; i < P.T.n; i++) { fputs(out[i], f); fputs(P.T.eol[i], f); free(out[i]); }
    fclose(f);
    free(out);

    par_str(ps, sizeof ps, x, E->nkr, E->nkr_pct);
    con("%s  run_%03d [%s]\n      %s\n", now_str(), E->run, step, ps);
    DWORD tick = GetTickCount();
    swprintf(p, MAX_PATH * 2, L"%ls\\screen.log", dir);
    run_proc(F.code2, dir, p);
    swprintf(p, MAX_PATH * 2, L"%ls\\collect_screen.txt", dir);
    wchar_t cr[MAX_PATH * 2];
    swprintf(cr, MAX_PATH * 2, L"%ls\\CollectResults.exe", dir);
    run_proc(cr, dir, p);
    E->ok = read_vs(dir, E, vs);
    double min = (GetTickCount() - tick) / 60000.0;
    if (E->ok && E->nvs > 1) {
        for (int i = 0; i < E->nvs; i++)
            con("      %s: RMS = %.5f (%.2f%% of mean experiment), area model/exp %.3f, k = %.3f\n",
                E->vlab[i], E->vrms[i], E->vpct[i], E->varea[i], E->vk[i]);
        con("      residual = sum of RMS%% = %.3f; Code2 + CollectResults %.1f min\n", E->rms, min);
        note_best((int)(E - ev));
    } else if (E->ok) {
        con("      RMS = %.5f J/keV/sr/ns (%.2f%% of mean experiment), area model/exp %.3f,\n"
            "      peak shift %+.1f eV, k = %.3f (RMS after k %.5f); Code2 + CollectResults %.1f min\n",
            E->rms, E->rms_pct, E->area, E->dpeak, E->k, E->rms_k, min);
        note_best((int)(E - ev));
    } else
        con("      FAILED: no comparison with the experiment (see run_%03d\\screen.log,\n"
            "      run_%03d\\results\\log.txt); counted as very bad; %.1f min\n", E->run, E->run, min);
    log_line(flog, E);
    return E->ok ? E->rms : BAD;
}

/* previous fit_runs.txt: reuse finished runs with the same kr_ratio and td_add */
static void load_log(const wchar_t *path)
{
    Text T;
    if (!read_text(path, &T)) return;
    for (int i = 0; i < T.n; i++) {
        const char *s = T.line[i];
        while (*s == ' ') s++;
        if (*s == '#' || !*s) continue;
        int run; double x[NPAR], nkr, pct, ratio, tda, r[6]; char st[16];
        if (sscanf(s, "%d %lf %lf %lf %lf %lf %lf %lf", &run, &x[0], &x[1], &x[2],
                   &nkr, &pct, &ratio, &tda) != 8) continue;
        if (fabs(ratio - F.kr_ratio) > 1e-3 * F.kr_ratio || fabs(tda - F.td_add) > 0.05) continue;
        int okline = sscanf(s, "%*d %*f %*f %*f %*f %*f %*f %*f %lf %lf %lf %lf %lf %lf %15s",
                            &r[0], &r[1], &r[2], &r[3], &r[4], &r[5], st) == 7 && !strcmp(st, "ok");
        if (!okline || nev >= MAXRUN * 2) continue;
        Eval *E = &ev[nev++];
        memset(E, 0, sizeof *E);
        E->run = run;
        for (int j = 0; j < NPAR; j++) E->x[j] = x[j];
        E->nkr = nkr; E->nkr_pct = pct;
        E->rms = r[0]; E->rms_pct = r[1]; E->k = r[2]; E->rms_k = r[3]; E->area = r[4]; E->dpeak = r[5];
        E->ok = 1;
        if (run > nruns) nruns = run;
    }
}

/* ------------------------------------------------------------ Nelder-Mead */

static int simplex_done(double (*s)[NPAR], const double *fv, int n, const char **why)
{
    double diam = 0;
    for (int i = 1; i <= n; i++)
        for (int k = 0; k < n; k++) {
            double d = fabs(s[i][k] - s[0][k]);
            if (d > diam) diam = d;
        }
    if (diam < 0.02) { *why = "simplex smaller than 2% of the ranges"; return 1; }
    if (fv[n] < BAD && fv[n] - fv[0] <= 1e-3 * fv[0]) { *why = "RMS differs by < 0.1% over the simplex"; return 1; }
    return 0;
}

static void nelder_mead(double *best_u)
{
    int n = nfree;
    double s[NPAR + 1][NPAR], fv[NPAR + 1];
    double u0[NPAR];
    for (int k = 0; k < n; k++) {
        int j = freej[k];
        u0[k] = F.have_x0 ? (F.x0[j] - F.lo[j]) / (F.hi[j] - F.lo[j]) : 0.5;
    }
    for (int i = 0; i <= n; i++) {
        for (int k = 0; k < n; k++) s[i][k] = u0[k];
        int up = 1;
        if (i > 0) {
            up = u0[i - 1] + 0.25 <= 1.0;
            s[i][i - 1] += up ? 0.25 : -0.25;
        }
        static char lab[64];
        if (i == 0) snprintf(lab, sizeof lab, F.have_x0 ? "start: the start point of fit.txt" : "start: centre of the ranges");
        else snprintf(lab, sizeof lab, "start: %s %c 1/4 of its range", PAR_NAME[freej[i - 1]], up ? '+' : '-');
        step = lab;
        fv[i] = evaluate(s[i]);
    }
    const char *why = "max_runs reached";
    int iter = 0;
    for (;;) {
        /* sort */
        for (int i = 1; i <= n; i++)
            for (int j = i; j > 0 && fv[j] < fv[j - 1]; j--) {
                double t = fv[j]; fv[j] = fv[j - 1]; fv[j - 1] = t;
                for (int k = 0; k < n; k++) { t = s[j][k]; s[j][k] = s[j - 1][k]; s[j - 1][k] = t; }
            }
        {
            double diam = 0;
            for (int i = 1; i <= n; i++)
                for (int k = 0; k < n; k++)
                    if (fabs(s[i][k] - s[0][k]) > diam) diam = fabs(s[i][k] - s[0][k]);
            char wb[32] = "very bad";
            if (fv[n] < BAD) snprintf(wb, sizeof wb, "%.5f", fv[n]);
            con("\n%s  simplex %d: RMS best %.5f, worst %s; size %.1f%% of the ranges\n",
                now_str(), ++iter, fv[0], wb, 100 * diam);
        }
        if (nruns >= F.max_runs) break;
        if (simplex_done(s, fv, n, &why)) break;
        double c[NPAR], xr[NPAR], xe[NPAR], xc[NPAR];
        for (int k = 0; k < n; k++) {
            c[k] = 0;
            for (int i = 0; i < n; i++) c[k] += s[i][k];
            c[k] /= n;
        }
        for (int k = 0; k < n; k++) xr[k] = c[k] + (c[k] - s[n][k]);
        step = "reflection of the worst point";
        double fr = evaluate(xr);
        if (fr < fv[0]) {
            for (int k = 0; k < n; k++) xe[k] = c[k] + 2 * (c[k] - s[n][k]);
            step = "expansion (reflection was the best)";
            double fe = evaluate(xe);
            if (fe < fr) { memcpy(s[n], xe, sizeof xe); fv[n] = fe; }
            else { memcpy(s[n], xr, sizeof xr); fv[n] = fr; }
            continue;
        }
        if (fr < fv[n - 1]) { memcpy(s[n], xr, sizeof xr); fv[n] = fr; continue; }
        int outside = fr < fv[n];
        for (int k = 0; k < n; k++)
            xc[k] = outside ? c[k] + 0.5 * (xr[k] - c[k]) : c[k] + 0.5 * (s[n][k] - c[k]);
        step = outside ? "contraction outside" : "contraction inside";
        double fc = evaluate(xc);
        if (fc < (outside ? fr : fv[n])) { memcpy(s[n], xc, sizeof xc); fv[n] = fc; continue; }
        step = "shrink towards the best point";
        for (int i = 1; i <= n; i++) {          /* shrink towards the best point */
            for (int k = 0; k < n; k++) s[i][k] = s[0][k] + 0.5 * (s[i][k] - s[0][k]);
            fv[i] = evaluate(s[i]);
        }
    }
    con("\n%s  stop: %s\n", now_str(), why);
    for (int k = 0; k < n; k++) best_u[k] = s[0][k];
}

/* --------------------------------------------------------------- report */

static int cmp_eval(const void *a, const void *b)
{
    const Eval *x = a, *y = b;
    double fx = x->ok ? x->rms : BAD, fy = y->ok ? y->rms : BAD;
    return fx < fy ? -1 : fx > fy;
}

static void report(void)
{
    static Eval S[MAXRUN * 2];
    int n = 0;
    for (int i = 0; i < nev; i++) if (ev[i].ok) S[n++] = ev[i];
    wchar_t p[MAX_PATH * 2];
    swprintf(p, MAX_PATH * 2, L"%ls\\fit_result.txt", base);
    FILE *f = _wfopen(p, L"w");
    if (!f) return;
    if (n == 0) {
        fprintf(f, "No successful runs.\n");
        con("No successful runs.\n");
        fclose(f);
        return;
    }
    qsort(S, n, sizeof S[0], cmp_eval);
    const Eval *B = &S[0];
    fprintf(f, "FitSpectrum result: %d runs, best is run_%03d\n\n", n, B->run);
    fprintf(f, "Best point\n");
    fprintf(f, "  Te      = %.1f eV   (TD = %.1f eV)\n", B->x[0], B->x[0] + F.td_add);
    fprintf(f, "  ne      = %.5g cm-3 (nD)\n", B->x[1]);
    fprintf(f, "  R       = %.3f mcm\n", B->x[2]);
    fprintf(f, "  nKr     = %.4g cm-3, N_Kr = %.1f%% of %.3g atoms\n", B->nkr, B->nkr_pct, F.kr_max);
    if (B->nvs > 1) {
        fprintf(f, "  residual = sum of RMS%% over the experiments = %.3f\n", B->rms);
        for (int i = 0; i < B->nvs; i++)
            fprintf(f, "  %s: RMS = %.5f (%.2f%% of mean experiment), area model/exp %.4f, k = %.4f\n",
                    B->vlab[i], B->vrms[i], B->vpct[i], B->varea[i], B->vk[i]);
        fputc('\n', f);
    } else {
        fprintf(f, "  RMS     = %.5f J/keV/sr/ns (%.2f%% of mean experiment)\n", B->rms, B->rms_pct);
        fprintf(f, "  area model/exp = %.4f, peak shift %.2f eV, k = %.4f, RMS after k = %.5f\n\n",
                B->area, B->dpeak, B->k, B->rms_k);
    }
    double lim = B->rms * (1 + F.near_frac);
    fprintf(f, "Runs with RMS <= %.5f (best x %.2f): spread of the parameters\n", lim, 1 + F.near_frac);
    double mn[NPAR], mx[NPAR]; int cnt = 0;
    for (int j = 0; j < NPAR; j++) { mn[j] = 1e300; mx[j] = -1e300; }
    for (int i = 0; i < n && S[i].rms <= lim; i++) {
        cnt++;
        for (int j = 0; j < NPAR; j++) {
            if (S[i].x[j] < mn[j]) mn[j] = S[i].x[j];
            if (S[i].x[j] > mx[j]) mx[j] = S[i].x[j];
        }
    }
    for (int j = 0; j < NPAR; j++)
        fprintf(f, "  %-3s %11.5g .. %-11.5g %s   (bounds %.5g .. %.5g)\n", PAR_NAME[j], mn[j], mx[j],
                PAR_UNIT[j], F.lo[j], F.hi[j]);
    fprintf(f, "  (%d runs)\n\nAll runs, best first\n", cnt);
    fputs(LOG_HEAD, f);
    for (int i = 0; i < n; i++) log_line(f, &S[i]);
    fclose(f);

    /* copy the best comparison */
    wchar_t dir[MAX_PATH * 2], vs[MAX_PATH * 2], dst[MAX_PATH * 2];
    swprintf(dir, MAX_PATH * 2, L"%ls\\run_%03d", base, B->run);
    Eval tmp = *B;
    if (read_vs(dir, &tmp, vs) && tmp.nvs == 1) {
        swprintf(dst, MAX_PATH * 2, L"%ls\\fit_best_vs.dat", base);
        CopyFileW(vs, dst, FALSE);
    } else if (tmp.nvs > 1) {          /* fit_best_vs_<experiment>.dat */
        wchar_t pat[MAX_PATH * 2];
        swprintf(pat, MAX_PATH * 2, L"%ls\\results\\*_vs_*.dat", dir);
        WIN32_FIND_DATAW fd;
        HANDLE h = FindFirstFileW(pat, &fd);
        if (h != INVALID_HANDLE_VALUE) {
            do {
                swprintf(vs, MAX_PATH * 2, L"%ls\\results\\%ls", dir, fd.cFileName);
                swprintf(dst, MAX_PATH * 2, L"%ls\\fit_best%ls", base, wcsstr(fd.cFileName, L"_vs_"));
                CopyFileW(vs, dst, FALSE);
            } while (FindNextFileW(h, &fd));
            FindClose(h);
        }
    }
    char ps[256];
    par_str(ps, sizeof ps, B->x, B->nkr, B->nkr_pct);
    con("\nRESULT (%d runs with results)\n  best: run_%03d  %s\n", n, B->run, ps);
    if (tmp.nvs > 1) {
        con("  residual = sum of RMS%% = %.3f\n", B->rms);
        for (int i = 0; i < tmp.nvs; i++)
            con("  %s: RMS = %.5f (%.2f%%), area model/exp %.3f, k = %.3f\n",
                tmp.vlab[i], tmp.vrms[i], tmp.vpct[i], tmp.varea[i], tmp.vk[i]);
    } else
        con("  RMS = %.5f (%.2f%% of mean experiment), area model/exp %.3f, peak shift %+.1f eV, k = %.3f\n",
            B->rms, B->rms_pct, B->area, B->dpeak, B->k);
    con("  runs with RMS <= %.5f (best x %.2f): %d; spread of the parameters among them:\n",
        lim, 1 + F.near_frac, cnt);
    for (int j = 0; j < NPAR; j++)
        con("    %-3s %.5g .. %.5g %s   (bounds %.5g .. %.5g)\n", PAR_NAME[j], mn[j], mx[j],
            PAR_UNIT[j], F.lo[j], F.hi[j]);
    con("  files: fit_result.txt, fit_runs.txt, fit_best_vs.dat (best model vs experiment)\n");
}

/* ----------------------------------------------------------------- main */

static int find_code2(void)
{
    if (F.code2[0]) {
        wchar_t p[MAX_PATH];
        swprintf(p, MAX_PATH, L"%ls\\%ls", base, F.code2);
        wcscpy(F.code2, p);
        return file_exists(F.code2);
    }
    wchar_t p[MAX_PATH * 2];
    swprintf(p, MAX_PATH * 2, L"%ls\\*.exe", base);
    WIN32_FIND_DATAW fd;
    HANDLE h = FindFirstFileW(p, &fd);
    int n = 0;
    if (h == INVALID_HANDLE_VALUE) return 0;
    do {
        if (!_wcsicmp(fd.cFileName, L"CollectResults.exe") || !_wcsicmp(fd.cFileName, L"FitSpectrum.exe"))
            continue;
        swprintf(F.code2, MAX_PATH, L"%ls\\%ls", base, fd.cFileName);
        n++;
    } while (FindNextFileW(h, &fd));
    FindClose(h);
    return n == 1;
}

int wmain(void)
{
    SetConsoleOutputCP(CP_UTF8);
    DWORD n = GetModuleFileNameW(NULL, base, MAX_PATH);
    if (n == 0 || n >= MAX_PATH) GetCurrentDirectoryW(MAX_PATH, base);
    else { wchar_t *s = wcsrchr(base, L'\\'); if (s) *s = 0; }

    char err[300];
    wchar_t p[MAX_PATH * 2];
    swprintf(p, MAX_PATH * 2, L"%ls\\fit_log.txt", base);
    fjour = _wfopen(p, L"a");
    if (fjour) fprintf(fjour, "==================================================================\n");
    con("%s  FitSpectrum started in %s\n\n", now_str(), utf8(base));
    swprintf(p, MAX_PATH * 2, L"%ls\\fit.txt", base);
    if (!read_fit(p, &F, err, sizeof err)) { con("%s\n", err); finish(1); }
    swprintf(p, MAX_PATH * 2, L"%ls\\Params2.inp", base);
    if (!load_template(p, &P, err, sizeof err)) { con("%s\n", err); finish(1); }
    if (!find_code2()) {
        con("Code2 exe not found: put exactly one Code2 exe here or set code2 = <name> in fit.txt\n");
        finish(1);
    }
    swprintf(p, MAX_PATH * 2, L"%ls\\CollectResults.exe", base);
    if (!file_exists(p)) { con("CollectResults.exe not found next to FitSpectrum.exe\n"); finish(1); }
    swprintf(p, MAX_PATH * 2, L"%ls\\settings.txt", base);
    if (!file_exists(p)) { con("settings.txt (with an lsf line) not found\n"); finish(1); }
    {
        WIN32_FIND_DATAW fd;
        swprintf(p, MAX_PATH * 2, L"%ls\\*experiment*.txt", base);
        HANDLE h = FindFirstFileW(p, &fd);
        if (h == INVALID_HANDLE_VALUE) { con("No *experiment*.txt file here\n"); finish(1); }
        con("Experiment: %s\n", utf8(fd.cFileName));
        FindClose(h);
    }
    if (P.R2 <= 0 || P.R3 < P.R2) { con("Params2.inp: R3 < R2 in the template\n"); finish(1); }

    nfree = 0;
    for (int j = 0; j < NPAR; j++) {
        con("  %-3s %.5g .. %.5g %s%s\n", PAR_NAME[j], F.lo[j], F.hi[j], PAR_UNIT[j],
            F.hi[j] > F.lo[j] ? "" : "  (fixed)");
        if (F.hi[j] > F.lo[j]) freej[nfree++] = j;
    }
    con("  nKr = ne x %.3g; Kr limit %.3g atoms; %s; Code2: %s\n", F.kr_ratio, F.kr_max,
        P.td ? "TD = Te + td_add" : "u3D lines kept", utf8(wcsrchr(F.code2, L'\\') + 1));
    con("  at most %d Code2 runs\n", F.max_runs);
    con("  residual: RMS of (convolved model conv_all - experiment) at the experiment points\n"
        "  inside the lsf interval of settings.txt, in J/keV/sr/ns (no free factor);\n"
        "  with several *experiment*.txt: the sum of their RMS in %% of the mean experiment\n");
    if (F.have_x0) con("  start point: Te %.5g eV, ne %.5g cm-3, R %.5g mcm\n", F.x0[0], F.x0[1], F.x0[2]);
    con("  method: Nelder-Mead simplex, start at the centre of the ranges (or start =); stop when the\n"
        "  simplex is < 2%% of the ranges, or RMS differs by < 0.1%% over it, or max_runs\n\n");

    swprintf(p, MAX_PATH * 2, L"%ls\\fit_runs.txt", base);
    load_log(p);
    if (nev) {
        con("fit_runs.txt: %d finished runs of an earlier start are reused (not recomputed):\n", nev);
        for (int i = 0; i < nev; i++) {
            char ps[256];
            par_str(ps, sizeof ps, ev[i].x, ev[i].nkr, ev[i].nkr_pct);
            con("  run_%03d  %s  RMS %.5f\n", ev[i].run, ps, ev[i].rms);
            if (best_i < 0 || ev[i].rms < ev[best_i].rms) best_i = i;
        }
        con("\n");
    }
    int fresh = !file_exists(p);
    flog = _wfopen(p, L"a");
    if (!flog) { con("Cannot write fit_runs.txt\n"); finish(1); }
    if (fresh) fputs(LOG_HEAD, flog);

    double u[NPAR];
    if (nfree == 0) { double z[NPAR] = {0}; evaluate(z); }
    else nelder_mead(u);
    report();
    finish(0);
    return 0;
}
