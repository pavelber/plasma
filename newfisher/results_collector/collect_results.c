/*
 * CollectResults - gathers the results of several Code2 (Co2feb26) runs.
 *
 * Put CollectResults.exe into a folder whose subfolders are Code2 runs and
 * double-click it in Windows Explorer (no command-line arguments are used).
 * The program works in the folder where the exe lies and creates there:
 *
 *   results\log.txt        which subfolders were found, which hold Code2
 *                          results, the element and the plasma parameters
 *   results\<subfolder>.txt  for every subfolder with results: the plasma
 *                          parameters of that run (from Params2.inp and
 *                          Params1.inp) and the first two columns of its
 *                          Frames.dat (hvKeV and YieFr1)
 *
 * A subfolder counts as a Code2 run with results when it holds Frames.dat.
 * Params2.inp is read the way Code2 reads it: by the order of its data lines
 * (a data line starts with a number), not by fixed line numbers, so a few
 * extra or missing comment lines do not matter. Both forms of the broadening
 * rows are understood: Doppler temperature TD [eV] (Co2feb26) and mean ion
 * velocity "u3D" [cm/s] (older Code2 versions); the kind is taken from the
 * comment text of that row.
 *
 * Build (WinLibs gcc, static exe):  mingw32-make
 *   or: gcc -O2 -static -municode -o CollectResults.exe collect_results.c
 */
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>
#include <ctype.h>
#include <stdarg.h>
#include <math.h>

#define NTP     10      /* t-points of the scenario (ntp in Code2) */
#define NZONE   3       /* BS, core, capsule */
#define NEL     4       /* element X, C, He, D */
#define MAXNUM  64
#define MAXROWS 400

static const char *ZONE_NAME[NZONE] = {"BS", "core", "capsule"};

/* ---------------------------------------------------------------- text out */

/* Output goes to up to two files at once (the run file and the log). */
typedef struct { FILE *f[2]; } Out;

static void out(Out *o, const char *fmt, ...)
{
    for (int i = 0; i < 2; i++) {
        if (!o->f[i]) continue;
        va_list ap;
        va_start(ap, fmt);
        vfprintf(o->f[i], fmt, ap);
        va_end(ap);
    }
}

static void con(const char *fmt, ...)   /* console, UTF-8 */
{
    va_list ap;
    va_start(ap, fmt);
    vprintf(fmt, ap);
    va_end(ap);
    fflush(stdout);
}

static char *utf8(const wchar_t *w)      /* static rotating buffers */
{
    static char buf[4][2048];
    static int k = 0;
    char *b = buf[k = (k + 1) % 4];
    if (!WideCharToMultiByte(CP_UTF8, 0, w, -1, b, sizeof buf[0], NULL, NULL))
        strcpy(b, "?");
    return b;
}

/* UTF-8 string padded with spaces to w characters (not bytes) */
static const char *pad(const char *s, int w)
{
    static char buf[4][1024];
    static int k = 0;
    char *b = buf[k = (k + 1) % 4];
    int chars = 0;
    for (const unsigned char *p = (const unsigned char *)s; *p; p++)
        if ((*p & 0xC0) != 0x80) chars++;
    snprintf(b, sizeof buf[0], "%s", s);
    size_t l = strlen(b);
    while (chars < w && l + 1 < sizeof buf[0]) { b[l++] = ' '; chars++; }
    b[l] = 0;
    return b;
}

/* Compact number: 0, 2.5, 4200, 1.0E+20, 3.2E-12 */
static const char *num(double v)
{
    static char buf[8][32];
    static int k = 0;
    char *b = buf[k = (k + 1) % 8];
    double a = v < 0 ? -v : v;
    if (v == 0) { strcpy(b, "0"); return b; }
    if (a >= 1e-3 && a < 1e5) {
        snprintf(b, 32, "%.6g", v);
        return b;
    }
    char t[32];
    snprintf(t, sizeof t, "%.3E", v);      /* 1.000E+20 */
    char *e = strchr(t, 'E');
    char mant[16];
    size_t m = (size_t)(e - t);
    memcpy(mant, t, m); mant[m] = 0;
    while (m > 0 && mant[m - 1] == '0' && mant[m - 2] != '.') mant[--m] = 0;
    int ex = atoi(e + 1);
    snprintf(b, 32, "%sE%+03d", mant, ex);
    return b;
}

/* ----------------------------------------------------------- file reading */

typedef struct { char **line; int n; } Lines;

static int read_lines(const wchar_t *path, Lines *L)
{
    L->line = NULL; L->n = 0;
    FILE *f = _wfopen(path, L"rb");
    if (!f) return 0;
    size_t cap = 0, len = 0;
    char *cur = NULL;
    int c, ncap = 0;
    for (;;) {
        c = fgetc(f);
        if (c == EOF || c == '\n') {
            if (c == EOF && len == 0) break;
            if (len > 0 && cur[len - 1] == '\r') len--;
            if (!cur) { cur = malloc(1); }
            cur[len] = 0;
            if (L->n == ncap) {
                ncap = ncap ? 2 * ncap : 256;
                L->line = realloc(L->line, ncap * sizeof(char *));
            }
            L->line[L->n++] = cur;
            cur = NULL; cap = len = 0;
            if (c == EOF) break;
            continue;
        }
        if (len + 2 > cap) { cap = cap ? 2 * cap : 256; cur = realloc(cur, cap); }
        cur[len++] = (char)c;
    }
    fclose(f);
    /* strip a UTF-8 BOM if any */
    if (L->n > 0 && (unsigned char)L->line[0][0] == 0xEF &&
        (unsigned char)L->line[0][1] == 0xBB && (unsigned char)L->line[0][2] == 0xBF)
        memmove(L->line[0], L->line[0] + 3, strlen(L->line[0] + 3) + 1);
    return 1;
}

static void free_lines(Lines *L)
{
    for (int i = 0; i < L->n; i++) free(L->line[i]);
    free(L->line);
    L->line = NULL; L->n = 0;
}

/* --------------------------------------------------- data-line parsing */

typedef struct {
    int lineno;            /* 1-based line number in the file */
    int n;                 /* how many leading numbers */
    double v[MAXNUM];
    const char *comment;   /* text after the numbers */
    int double_comma;      /* ",," seen among the numbers */
} Row;

static int is_sep(char c) { return c == ' ' || c == '\t' || c == ','; }

/* Parses the leading numbers of a line ("1.0d20,  2.0e4  3000." ...).
   Returns the count; 0 means the line is a comment line. */
static int parse_row(const char *s, Row *r)
{
    const char *p = s;
    r->n = 0; r->double_comma = 0; r->comment = "";
    int commas = 0;
    for (;;) {
        commas = 0;
        while (*p && is_sep(*p)) { if (*p == ',') commas++; p++; }
        if (commas > 1 && r->n > 0) r->double_comma = 1;
        if (!*p) break;
        const char *q = p;
        while (*q && !is_sep(*q)) q++;
        size_t len = (size_t)(q - p);
        char tok[64];
        if (len == 0 || len >= sizeof tok) break;
        memcpy(tok, p, len); tok[len] = 0;
        for (char *t = tok; *t; t++) if (*t == 'd' || *t == 'D') *t = 'e';
        char *end;
        double v = strtod(tok, &end);
        if (end == tok || *end != 0 || !(isdigit((unsigned char)tok[0]) ||
            ((tok[0] == '-' || tok[0] == '+' || tok[0] == '.') &&
             (isdigit((unsigned char)tok[1]) || tok[1] == '.'))))
            break;                         /* first non-number: comment starts */
        if (r->n < MAXNUM) r->v[r->n++] = v;
        p = q;
    }
    while (*p && is_sep(*p)) p++;
    r->comment = p;
    return r->n;
}

/* Case-insensitive search in ASCII text */
static const char *stristr(const char *h, const char *n)
{
    size_t ln = strlen(n);
    for (; *h; h++)
        if (_strnicmp(h, n, ln) == 0) return h;
    return NULL;
}

/* "ni [i/cc] of Kr in BS." -> "Kr" */
static int element_from_comment(const char *c, char *name, size_t sz)
{
    const char *p = stristr(c, " of ");
    if (!p) return 0;
    p += 4;
    while (*p == ' ') p++;
    size_t k = 0;
    while (p[k] && !is_sep(p[k]) && k + 1 < sz) { name[k] = p[k]; k++; }
    name[k] = 0;
    return k > 0;
}

/* ----------------------------------------------------- Code2 parameters */

typedef struct {
    int ok;                       /* Params2.inp read and complete */
    char err[300];
    char warn[1200];
    double FrL, tstep, strt, stop, tiInf, W2max;
    double FrP[MAXNUM]; int nFrP;
    double t[NTP], Nbs[NTP], R[3][NTP];
    double dc; int have_dc;
    double rdi[MAXNUM]; int nrdi;
    double ni[NZONE][NEL][NTP];
    double Te[NZONE][NTP];
    double Dop[NZONE][NTP];
    int dop_kind;                 /* 1 = TD [eV], 2 = u3D [cm/s], 0 = unknown */
    double bp[NZONE][NTP], bc[NZONE][NTP], bw[NZONE][NTP];
    int have_beam;
    char el[NEL][16];             /* element names from ni comments */
    double mass[NEL]; int have_mass;
    char el_p1[NEL][16];          /* names from Params1.inp mass lines */
} Params;

static void addwarn(Params *P, const char *fmt, ...)
{
    size_t l = strlen(P->warn);
    if (l + 2 >= sizeof P->warn) return;
    va_list ap;
    va_start(ap, fmt);
    vsnprintf(P->warn + l, sizeof P->warn - l, fmt, ap);
    va_end(ap);
    l = strlen(P->warn);
    if (l + 1 < sizeof P->warn) { P->warn[l] = '\n'; P->warn[l + 1] = 0; }
}

static void copy10(double *dst, const Row *r) { for (int i = 0; i < NTP; i++) dst[i] = r->v[i]; }

static void read_params2(const wchar_t *path, Params *P)
{
    Lines L;
    if (!read_lines(path, &L)) { snprintf(P->err, sizeof P->err, "cannot open Params2.inp"); return; }

    static Row rows[MAXROWS];
    int nr = 0;
    for (int i = 0; i < L.n && nr < MAXROWS; i++) {
        Row r;
        if (parse_row(L.line[i], &r) > 0) {
            r.lineno = i + 1;
            rows[nr++] = r;
        }
    }
    /* comments point into L; keep L alive until the end of this function */

    if (nr < 7) { snprintf(P->err, sizeof P->err, "Params2.inp: only %d data lines", nr); goto done; }
    P->FrL = rows[0].v[0]; P->tstep = rows[1].v[0]; P->strt = rows[2].v[0];
    P->stop = rows[3].v[0]; P->tiInf = rows[4].v[0]; P->W2max = rows[5].v[0];
    P->nFrP = rows[6].n;
    for (int i = 0; i < rows[6].n; i++) P->FrP[i] = rows[6].v[i];

    /* After the frame centres: rows with >= 10 numbers are, in order,
       t-points, Nbs, R1, R2, R3, ni (zone by zone, 4 elements each),
       Te (3 zones), TD or u3D (3 zones), e-beam part, centre, width.
       A short row between Nbs and R1 is "dc", between R3 and ni is "rdi". */
    int k = 7, nfull = 0;
    Row *full[64];
    int stage_rows = 0;
    for (; k < nr && nfull < 64; k++) {
        Row *r = &rows[k];
        if (r->n >= NTP) {
            if (r->double_comma)
                addwarn(P, "Params2.inp line %d has \",,\": Fortran list-directed read takes it as an"
                           " empty value (the variable keeps its previous value); here it is skipped",
                        r->lineno);
            if (r->n > NTP && nfull < 23)
                addwarn(P, "Params2.inp line %d has %d numbers, only the first %d are used",
                        r->lineno, r->n, NTP);
            full[nfull++] = r;
        } else {
            if (nfull == 2 && !P->have_dc && r->n == 1) { P->dc = r->v[0]; P->have_dc = 1; }
            else if (nfull == 5 && P->nrdi == 0) {
                P->nrdi = r->n;
                for (int i = 0; i < r->n; i++) P->rdi[i] = r->v[i];
            } else if (nfull >= 2 && nfull < 23) {
                addwarn(P, "Params2.inp line %d: expected %d numbers, found %d (line skipped)",
                        r->lineno, NTP, r->n);
            } else if (nfull >= 23) {
                break;   /* nqInf, LaInf, AskInf ... : not needed */
            }
        }
    }
    (void)stage_rows;
    if (nfull < 23) {
        snprintf(P->err, sizeof P->err,
                 "Params2.inp: found only %d lines with %d numbers, need at least 23", nfull, NTP);
        goto done;
    }
    copy10(P->t, full[0]);
    copy10(P->Nbs, full[1]);
    for (int j = 0; j < 3; j++) copy10(P->R[j], full[2 + j]);
    for (int z = 0; z < NZONE; z++)
        for (int e = 0; e < NEL; e++) {
            Row *r = full[5 + z * NEL + e];
            copy10(P->ni[z][e], r);
            char nm[16];
            if (element_from_comment(r->comment, nm, sizeof nm)) {
                if (z == 0) strcpy(P->el[e], nm);
                else if (P->el[e][0] && strcmp(P->el[e], nm) != 0)
                    addwarn(P, "Params2.inp line %d: comment says \"%s\", BS line says \"%s\"",
                            r->lineno, nm, P->el[e]);
            }
        }
    for (int z = 0; z < NZONE; z++) copy10(P->Te[z], full[17 + z]);
    for (int z = 0; z < NZONE; z++) copy10(P->Dop[z], full[20 + z]);
    {
        const char *c = full[20]->comment;
        if (stristr(c, "u3D")) P->dop_kind = 2;
        else if (stristr(c, "Doppler") || stristr(c, "TD")) P->dop_kind = 1;
        else {
            /* look at the comment lines just above the row */
            int ln = full[20]->lineno - 2;   /* 0-based index of previous line */
            for (int i = ln; i >= 0 && i >= ln - 2; i--) {
                if (stristr(L.line[i], "u3D")) { P->dop_kind = 2; break; }
                if (stristr(L.line[i], "Doppler")) { P->dop_kind = 1; break; }
            }
        }
        if (P->dop_kind == 0)
            addwarn(P, "Params2.inp line %d: cannot tell TD [eV] from u3D [cm/s] by its comment",
                    full[20]->lineno);
    }
    if (nfull >= 32) {
        P->have_beam = 1;
        for (int z = 0; z < NZONE; z++) {
            copy10(P->bp[z], full[23 + z]);
            copy10(P->bc[z], full[26 + z]);
            copy10(P->bw[z], full[29 + z]);
        }
    }
    P->ok = 1;
done:
    free_lines(&L);
}

/* Params1.inp: the four "... ion mass" lines give element names and masses */
static void read_params1(const wchar_t *path, Params *P)
{
    Lines L;
    if (!read_lines(path, &L)) return;
    int e = 0;
    for (int i = 0; i < L.n && e < NEL; i++) {
        Row r;
        if (parse_row(L.line[i], &r) == 1 && stristr(r.comment, "ion mass")) {
            P->mass[e] = r.v[0];
            size_t k = 0;
            const char *c = r.comment;
            while (c[k] && !is_sep(c[k]) && k < 15) { P->el_p1[e][k] = c[k]; k++; }
            P->el_p1[e][k] = 0;
            e++;
        }
    }
    P->have_mass = (e == NEL);
    free_lines(&L);
}

/* t-point i takes part in the run if the broken line around it touches [strt, stop] */
static int tpoint_used(const Params *P, int i)
{
    double lo = i > 0 ? P->t[i - 1] : P->t[i];
    double hi = i < NTP - 1 ? P->t[i + 1] : P->t[i];
    return lo <= P->stop && hi >= P->strt;
}

static void row_out(Out *o, const char *label, const double *v, double scale)
{
    out(o, "  %-24s", label);
    for (int i = 0; i < NTP; i++) out(o, " %10s", num(v[i] * scale));
    out(o, "\n");
}

static int any_nonzero(const double a[NZONE][NTP])
{
    for (int z = 0; z < NZONE; z++)
        for (int i = 0; i < NTP; i++)
            if (a[z][i] != 0) return 1;
    return 0;
}

static const char *elname(const Params *P, int e)
{
    static const char *def[NEL] = {"X", "C", "He", "D"};
    if (P->el[e][0]) return P->el[e];
    if (P->el_p1[e][0]) return P->el_p1[e];
    return def[e];
}

static void params_out(Out *o, const Params *P)
{
    char lab[64];
    out(o, "Element #1 (main): %s;  others: %s, %s, %s\n",
        elname(P, 0), elname(P, 1), elname(P, 2), elname(P, 3));
    if (P->have_mass)
        out(o, "Ion masses [amu] (Params1.inp): %s %s, %s %s, %s %s, %s %s\n",
            elname(P, 0), num(P->mass[0]), elname(P, 1), num(P->mass[1]),
            elname(P, 2), num(P->mass[2]), elname(P, 3), num(P->mass[3]));
    out(o, "Line broadening input: %s\n",
        P->dop_kind == 1 ? "TD = Doppler temperature [eV]" :
        P->dop_kind == 2 ? "u3D = mean ion velocity of collective motion [cm/s]" : "unknown");
    out(o, "\n");
    out(o, "Time (Params2.inp)\n");
    out(o, "  %-24s %s ps\n", "Frame duration FrL", num(P->FrL * 1e12));
    out(o, "  %-24s %s ps\n", "Time step tstep", num(P->tstep * 1e12));
    out(o, "  %-24s %s ps\n", "Start time", num(P->strt * 1e12));
    out(o, "  %-24s %s ps\n", "Stop time", num(P->stop * 1e12));
    out(o, "  %-24s %s ps\n", "tiInf", num(P->tiInf * 1e12));
    out(o, "  %-24s", "Frame centres [ps]");
    for (int i = 0; i < P->nFrP; i++) {
        int done = P->FrP[i] + P->FrL / 2 < P->stop;
        out(o, " %s%s", num(P->FrP[i] * 1e12), done ? "" : "(-)");
    }
    out(o, "\n");
    out(o, "  %-24s (-) = frame not finished before Stop time, it stays empty\n", "");
    out(o, "  %-24s %s\n", "W2max", num(P->W2max));
    if (P->have_dc) out(o, "  %-24s %s um\n", "dc", num(P->dc));
    if (P->nrdi) {
        out(o, "  %-24s", "rdi [um]");
        for (int i = 0; i < P->nrdi; i++) out(o, " %s", num(P->rdi[i]));
        out(o, "\n");
    }
    out(o, "\n");
    out(o, "Scenario, %d t-points (linear between t-points)\n", NTP);
    out(o, "  %-24s", "");
    for (int i = 0; i < NTP; i++) { char h[8]; snprintf(h, sizeof h, "t%d", i + 1); out(o, " %10s", h); }
    out(o, "\n");
    row_out(o, "t [ps]", P->t, 1e12);
    out(o, "  %-24s", "used up to Stop time");
    for (int i = 0; i < NTP; i++) out(o, " %10s", tpoint_used(P, i) ? "yes" : "-");
    out(o, "\n");
    row_out(o, "Nbs (number of BSs)", P->Nbs, 1);
    row_out(o, "R1 BS radius [um]", P->R[0], 1);
    row_out(o, "R2 core radius [um]", P->R[1], 1);
    row_out(o, "R3 capsule radius [um]", P->R[2], 1);
    for (int z = 0; z < NZONE; z++)
        for (int e = 0; e < NEL; e++) {
            snprintf(lab, sizeof lab, "ni %s %s [i/cc]", elname(P, e), ZONE_NAME[z]);
            row_out(o, lab, P->ni[z][e], 1);
        }
    for (int z = 0; z < NZONE; z++) {
        snprintf(lab, sizeof lab, "Te=Ti %s [eV]", ZONE_NAME[z]);
        row_out(o, lab, P->Te[z], 1);
    }
    for (int z = 0; z < NZONE; z++) {
        snprintf(lab, sizeof lab, "%s %s %s", P->dop_kind == 2 ? "u3D" : P->dop_kind == 1 ? "TD" : "TD/u3D",
                 ZONE_NAME[z], P->dop_kind == 2 ? "[cm/s]" : P->dop_kind == 1 ? "[eV]" : "");
        row_out(o, lab, P->Dop[z], 1);
    }
    if (P->have_beam) {
        if (any_nonzero(P->bp)) {
            for (int z = 0; z < NZONE; z++) {
                snprintf(lab, sizeof lab, "e-beam part %s", ZONE_NAME[z]);
                row_out(o, lab, P->bp[z], 1);
            }
            for (int z = 0; z < NZONE; z++) {
                snprintf(lab, sizeof lab, "e-beam centre %s [keV]", ZONE_NAME[z]);
                row_out(o, lab, P->bc[z], 1);
            }
            for (int z = 0; z < NZONE; z++) {
                snprintf(lab, sizeof lab, "e-beam width %s [keV]", ZONE_NAME[z]);
                row_out(o, lab, P->bw[z], 1);
            }
        } else {
            out(o, "  %-24s 0 in all zones and t-points\n", "e-beam part");
        }
    }
}

/* Run file: the scenario rows from Nbs on, value at the first t-point only */
static void params_t1_out(FILE *f, const Params *P)
{
    char lab[64];
#define T1(label, v) fprintf(f, "  %-24s %10s\n", label, num((v)[0]))
    T1("Nbs (number of BSs)", P->Nbs);
    T1("R1 BS radius [um]", P->R[0]);
    T1("R2 core radius [um]", P->R[1]);
    T1("R3 capsule radius [um]", P->R[2]);
    for (int z = 0; z < NZONE; z++)
        for (int e = 0; e < NEL; e++) {
            snprintf(lab, sizeof lab, "ni %s %s [i/cc]", elname(P, e), ZONE_NAME[z]);
            T1(lab, P->ni[z][e]);
        }
    for (int z = 0; z < NZONE; z++) {
        snprintf(lab, sizeof lab, "Te=Ti %s [eV]", ZONE_NAME[z]);
        T1(lab, P->Te[z]);
    }
    for (int z = 0; z < NZONE; z++) {
        snprintf(lab, sizeof lab, "%s %s %s", P->dop_kind == 2 ? "u3D" : P->dop_kind == 1 ? "TD" : "TD/u3D",
                 ZONE_NAME[z], P->dop_kind == 2 ? "[cm/s]" : P->dop_kind == 1 ? "[eV]" : "");
        T1(lab, P->Dop[z]);
    }
    if (P->have_beam) {
        for (int z = 0; z < NZONE; z++) {
            snprintf(lab, sizeof lab, "e-beam part %s", ZONE_NAME[z]);
            T1(lab, P->bp[z]);
        }
        if (any_nonzero(P->bp))
            for (int z = 0; z < NZONE; z++) {
                snprintf(lab, sizeof lab, "e-beam centre %s [keV]", ZONE_NAME[z]);
                T1(lab, P->bc[z]);
                snprintf(lab, sizeof lab, "e-beam width %s [keV]", ZONE_NAME[z]);
                T1(lab, P->bw[z]);
            }
    }
#undef T1
}

/* ------------------------------------------------ formula (expression) */

/* A small expression parser for user kernels: numbers, x, pi, e,
   + - * / ^ (power, right-assoc.), unary minus, parentheses and
   functions exp sqrt abs sin cos tan atan log (natural) log10. */
enum { N_NUM, N_X, N_ADD, N_SUB, N_MUL, N_DIV, N_POW, N_NEG, N_FN };
enum { F_EXP, F_SQRT, F_ABS, F_SIN, F_COS, F_TAN, F_ATAN, F_LOG, F_LOG10, F_COUNT };
static const char *FN_NAME[F_COUNT] = {"exp", "sqrt", "abs", "sin", "cos", "tan", "atan", "log", "log10"};

#define MAXNODE 256
typedef struct { int op, fn, a, b; double v; } Node;
typedef struct {
    Node n[MAXNODE]; int nn, root;
    const char *s; int pos;
    char err[160];
} Expr;

static int ex_node(Expr *E, int op, int a, int b, double v, int fn)
{
    if (E->nn >= MAXNODE) { if (!E->err[0]) snprintf(E->err, sizeof E->err, "formula too long"); return 0; }
    Node *d = &E->n[E->nn];
    d->op = op; d->a = a; d->b = b; d->v = v; d->fn = fn;
    return E->nn++;
}
static void ex_ws(Expr *E) { while (E->s[E->pos] == ' ' || E->s[E->pos] == '\t') E->pos++; }
static int ex_sum(Expr *E);

static int ex_atom(Expr *E)
{
    ex_ws(E);
    const char *p = E->s + E->pos;
    if (*p == '(') {
        E->pos++;
        int r = ex_sum(E);
        ex_ws(E);
        if (E->s[E->pos] != ')') { if (!E->err[0]) snprintf(E->err, sizeof E->err, "')' expected at position %d", E->pos + 1); return 0; }
        E->pos++;
        return r;
    }
    if (isdigit((unsigned char)*p) || (*p == '.' && isdigit((unsigned char)p[1]))) {
        char *end;
        double v = strtod(p, &end);
        E->pos += (int)(end - p);
        return ex_node(E, N_NUM, 0, 0, v, 0);
    }
    if (isalpha((unsigned char)*p)) {
        char id[16]; int k = 0;
        while ((isalnum((unsigned char)p[k]) || p[k] == '_') && k < 15) { id[k] = (char)tolower((unsigned char)p[k]); k++; }
        id[k] = 0;
        E->pos += k;
        if (!strcmp(id, "x")) return ex_node(E, N_X, 0, 0, 0, 0);
        if (!strcmp(id, "pi")) return ex_node(E, N_NUM, 0, 0, 3.14159265358979323846, 0);
        if (!strcmp(id, "e")) return ex_node(E, N_NUM, 0, 0, 2.71828182845904523536, 0);
        for (int f = 0; f < F_COUNT; f++)
            if (!strcmp(id, FN_NAME[f])) {
                ex_ws(E);
                if (E->s[E->pos] != '(') { if (!E->err[0]) snprintf(E->err, sizeof E->err, "'(' expected after %s", id); return 0; }
                int a = ex_atom(E);
                return ex_node(E, N_FN, a, 0, 0, f);
            }
        if (!E->err[0]) snprintf(E->err, sizeof E->err, "unknown name \"%s\" (the variable is x)", id);
        return 0;
    }
    if (!E->err[0])
        snprintf(E->err, sizeof E->err, *p ? "unexpected '%c' at position %d" : "formula ends too early",
                 *p, E->pos + 1);
    return 0;
}
static int ex_unary(Expr *E);
static int ex_pow(Expr *E)
{
    int a = ex_atom(E);
    ex_ws(E);
    if (E->s[E->pos] == '^' || (E->s[E->pos] == '*' && E->s[E->pos + 1] == '*')) {
        E->pos += E->s[E->pos] == '^' ? 1 : 2;
        int b = ex_unary(E);                       /* right-associative, 2^-x allowed */
        return ex_node(E, N_POW, a, b, 0, 0);
    }
    return a;
}
static int ex_unary(Expr *E)
{
    ex_ws(E);
    if (E->s[E->pos] == '-') { E->pos++; return ex_node(E, N_NEG, ex_unary(E), 0, 0, 0); }
    if (E->s[E->pos] == '+') { E->pos++; return ex_unary(E); }
    return ex_pow(E);
}
static int ex_prod(Expr *E)
{
    int a = ex_unary(E);
    for (;;) {
        ex_ws(E);
        char c = E->s[E->pos];
        if ((c == '*' && E->s[E->pos + 1] != '*') || c == '/') {
            E->pos++;
            a = ex_node(E, c == '*' ? N_MUL : N_DIV, a, ex_unary(E), 0, 0);
        } else return a;
    }
}
static int ex_sum(Expr *E)
{
    int a = ex_prod(E);
    for (;;) {
        ex_ws(E);
        char c = E->s[E->pos];
        if (c == '+' || c == '-') {
            E->pos++;
            a = ex_node(E, c == '+' ? N_ADD : N_SUB, a, ex_prod(E), 0, 0);
        } else return a;
    }
}
static int ex_compile(Expr *E, const char *s)
{
    memset(E, 0, sizeof *E);
    E->s = s;
    E->root = ex_sum(E);
    ex_ws(E);
    if (!E->err[0] && E->s[E->pos])
        snprintf(E->err, sizeof E->err, "unexpected '%c' at position %d", E->s[E->pos], E->pos + 1);
    E->s = NULL;
    return E->err[0] == 0;
}
static double ex_eval(const Expr *E, int i, double x)
{
    const Node *d = &E->n[i];
    switch (d->op) {
    case N_NUM: return d->v;
    case N_X:   return x;
    case N_ADD: return ex_eval(E, d->a, x) + ex_eval(E, d->b, x);
    case N_SUB: return ex_eval(E, d->a, x) - ex_eval(E, d->b, x);
    case N_MUL: return ex_eval(E, d->a, x) * ex_eval(E, d->b, x);
    case N_DIV: return ex_eval(E, d->a, x) / ex_eval(E, d->b, x);
    case N_POW: return pow(ex_eval(E, d->a, x), ex_eval(E, d->b, x));
    case N_NEG: return -ex_eval(E, d->a, x);
    case N_FN: {
        double a = ex_eval(E, d->a, x);
        switch (d->fn) {
        case F_EXP: return exp(a);   case F_SQRT: return sqrt(a); case F_ABS: return fabs(a);
        case F_SIN: return sin(a);   case F_COS: return cos(a);   case F_TAN: return tan(a);
        case F_ATAN: return atan(a); case F_LOG: return log(a);   case F_LOG10: return log10(a);
        }
    }
    }
    return 0;
}

/* --------------------------------------------------------------- settings */

enum { K_GAUSS, K_LORENTZ, K_BOX, K_FORMULA };
static const char *KIND_NAME[] = {"gauss", "lorentz", "box", "formula"};

typedef struct {
    double emin, emax;        /* [eV] */
    int kind;
    double w;                 /* FWHM (gauss, lorentz), full width (box), half window (formula) [eV] */
    double H, h, norm;        /* half window, integration step, integral of K over the window */
    char text[200];           /* formula text */
    Expr ex;
    int lineno;
} Section;

#define MAXE   256
#define MAXSEC 32
#define MAXLSF 8

/* Line spread function = sum of three normalized gaussians on [emin, emax]:
   f(x) = sum_k amp_k / (sqrt(2 pi) sigma_k) exp(-x^2 / (2 sigma_k^2)), keV */
typedef struct {
    double emin, emax;        /* [keV] */
    double amp[3], sig[3];    /* sig [keV] */
    double shift;             /* optional 9th number: model moved by +shift [eV] before the comparison */
    int lineno;
} Lsf;

typedef struct {
    int found;                /* settings.txt existed */
    double lineE[MAXE]; char lineEs[MAXE][64]; int nlineE;
    double opE[MAXE];   char opEs[MAXE][64];   int nopE;
    double factor;
    double col3;              /* column 3 = column 2 * col3 in <run>.txt and Spektrum.dat */
    double min_R1, min_ne;    /* short tables: active-zone limits [um], [e/cc] */
    Section sec[MAXSEC]; int nsec;
    Lsf lsf[MAXLSF]; int nlsf;
    char err[2000];
} Settings;

static void seterr(Settings *S, const char *fmt, ...)
{
    size_t l = strlen(S->err);
    if (l + 2 >= sizeof S->err) return;
    va_list ap;
    va_start(ap, fmt);
    vsnprintf(S->err + l, sizeof S->err - l, fmt, ap);
    va_end(ap);
    l = strlen(S->err);
    if (l + 1 < sizeof S->err) { S->err[l] = '\n'; S->err[l + 1] = 0; }
}

static double kernel(const Section *s, double x)
{
    switch (s->kind) {
    case K_GAUSS: {
        double sg = s->w / 2.3548200450309493;           /* FWHM = 2 sqrt(2 ln2) sigma */
        return exp(-0.5 * x * x / (sg * sg));
    }
    case K_LORENTZ: { double g = 0.5 * s->w; return g * g / (x * x + g * g); }
    case K_BOX:     return fabs(x) <= 0.5 * s->w ? 1.0 : 0.0;
    case K_FORMULA: return ex_eval(&s->ex, s->ex.root, x);
    }
    return 0;
}

static void section_prepare(Settings *S, Section *s)
{
    switch (s->kind) {
    case K_GAUSS:   s->H = 3.0 * s->w;  s->h = s->w / 20;  break;   /* +-3 FWHM = +-7 sigma */
    case K_LORENTZ: s->H = 50.0 * s->w; s->h = s->w / 20;  break;   /* wings: 99.4 % inside */
    case K_BOX:     s->H = 0.5 * s->w;  s->h = s->w / 200; break;
    case K_FORMULA: s->H = s->w;        s->h = s->w / 1000; break;
    }
    int n = 40000;
    double dx = 2 * s->H / n, sum = 0;
    for (int i = 0; i < n; i++) sum += kernel(s, -s->H + (i + 0.5) * dx);
    s->norm = sum * dx;
    if (!(s->norm > 0) || !isfinite(s->norm)) {
        seterr(S, "settings.txt line %d: integral of the function over [-%s, %s] eV is %s, it must be > 0",
               s->lineno, num(s->H), num(s->H), num(s->norm));
        s->norm = 0;
    }
}

static int parse_numbers(Settings *S, int ln, const char *p, double *v, char (*vs)[64], int *n)
{
    for (;;) {
        while (*p && is_sep(*p)) p++;
        if (!*p) return 1;
        const char *q = p;
        while (*q && !is_sep(*q)) q++;
        char tok[64];
        size_t len = (size_t)(q - p);
        if (len >= sizeof tok) len = sizeof tok - 1;
        memcpy(tok, p, len); tok[len] = 0;
        char *end;
        double x = strtod(tok, &end);
        if (end == tok || *end) { seterr(S, "settings.txt line %d: \"%s\" is not a number", ln, tok); return 0; }
        if (*n < MAXE) { v[*n] = x; snprintf(vs[*n], 64, "%s", tok); (*n)++; }
        p = q;
    }
}

static const char *SETTINGS_TEMPLATE =
"# CollectResults: настройки. Файл лежит рядом с CollectResults.exe.\n"
"# Строки, начинающиеся с #, - комментарии. Ключ = значение. Регистр ключей не важен.\n"
"# Строки с одним ключом можно повторять: значения добавляются.\n"
"# Всё ниже применяется ко всем расчётам в папке.\n"
"\n"
"# 1. Таблица \"УШИРЕНИЯ\": энергии фотона hvCeV [эВ] в точности как в CorLineInfo.dat,\n"
"#    BSsLineInfo.dat, CapLineInfo.dat (первый столбец). Нет такой энергии - \"не найдено\".\n"
"line_energies_eV =\n"
"# пример: line_energies_eV = 13031.189 13084.100\n"
"\n"
"# 5. Таблица \"OPACITY\": энергии hvKeV [кэВ] в точности как в EffSpIns.dat (первый столбец).\n"
"opacity_energies_keV =\n"
"# пример: opacity_energies_keV = 13.20104\n"
"\n"
"# Сокращённые таблицы results\\<расчёт>_tables_short.txt - только активные слои плазмы:\n"
"#   BS не включается, если R1 < active_min_R1_um [мкм] (при любой плотности);\n"
"#   core и capsule не включаются, если электронная плотность Dene (CoreInfo.dat,\n"
"#   CapInfo.dat в момент печати таблиц) < active_min_ne [e/cc].\n"
"active_min_R1_um = 0.01\n"
"active_min_ne = 1e14\n"
"\n"
"# 3. На это число умножается колонка YieFr1 из Frames.dat (до конволюции).\n"
"frames_factor = 1\n"
"\n"
"# Колонка 3 в results\\<расчёт>.txt и <расчёт>_Spektrum.dat = колонка 2 * это число.\n"
"column3_factor = 40000\n"
"\n"
"# 4. Конволюция YieFr1 (после умножения) по участкам спектра -> results\\<расчёт>_Spektrum.dat\n"
"#    section = Emin Emax вид параметры      (Emin, Emax и ширины - в эВ)\n"
"#      вид gauss   W   - Гаусс, W = FWHM\n"
"#      вид lorentz W   - Лоренц, W = FWHM\n"
"#      вид box     W   - прямоугольник полной ширины W\n"
"#      вид formula H f(x) - своя функция f(x), x = E' - E [эВ], считается на [-H, H], вне - 0.\n"
"#               Можно: числа, x, pi, e, + - * / ^, скобки, exp sqrt abs sin cos tan atan log log10.\n"
"#    Каждая функция нормируется на 1 (интеграл по окну). Точка спектра E берёт функцию того\n"
"#    участка, в который попадает (Emin <= E < Emax); точки вне всех участков не меняются.\n"
"# примеры:\n"
"# section = 12700 14000 gauss 20\n"
"# section = 14000 20000 lorentz 10\n"
"# section = 20000 26000 box 50\n"
"# section = 26000 35000 formula 200 exp(-abs(x)/30)\n"
"\n"
"# Свёртка с функцией разрешения (LSF) на интервале -> results\\<расчёт>_LSF_<Emin>-<Emax>.dat\n"
"#    lsf = Emin Emax  amp0 sigma0  amp2 sigma2  ampP sigmaP     (всё в кэВ)\n"
"#    f(x) = сумма трёх гауссиан amp/(sqrt(2pi) sigma) exp(-x^2/(2 sigma^2)), нормируется на 1.\n"
"#    Сворачивается YieFr1 * frames_factor * column3_factor. В файле только точки интервала:\n"
"#    hvKeV, исходный спектр, свёртка по точкам внутри интервала (снаружи 0), свёртка с учётом\n"
"#    спектра снаружи. Обе свёртки домножаются так, чтобы площадь в интервале была как до свёртки.\n"
"#    Kr He-a (кварц) и He-b (Ge), DHIRES:\n"
"lsf = 12.8  13.3   0.41575370 0.0029665700  0.29025258 0.0042393156  0.29486563 0.030029915\n"
"lsf = 15.05 15.6   0.37900504 0.0027950629  0.28689124 0.0049833294  0.33673842 0.031497766\n";

static void read_settings(const wchar_t *path, Settings *S)
{
    memset(S, 0, sizeof *S);
    S->factor = 1.0;
    S->col3 = 40000.0;
    S->min_R1 = 0.01;
    S->min_ne = 1e14;
    Lines L;
    if (!read_lines(path, &L)) {
        FILE *f = _wfopen(path, L"wb");
        if (f) { fputs(SETTINGS_TEMPLATE, f); fclose(f); }
        return;
    }
    S->found = 1;
    for (int i = 0; i < L.n; i++) {
        int ln = i + 1;
        char *s = L.line[i];
        while (*s == ' ' || *s == '\t') s++;
        if (!*s || *s == '#') continue;
        char *eq = strchr(s, '=');
        if (!eq) { seterr(S, "settings.txt line %d: no '=' in \"%s\"", ln, s); continue; }
        char key[40]; size_t k = 0;
        for (char *p = s; p < eq && k + 1 < sizeof key; p++) if (*p != ' ' && *p != '\t') key[k++] = *p;
        key[k] = 0;
        char *val = eq + 1;
        char *hash = strchr(val, '#');            /* comment after the value */
        if (hash) *hash = 0;
        while (*val == ' ' || *val == '\t') val++;
        char *t = val + strlen(val);
        while (t > val && (t[-1] == ' ' || t[-1] == '\t')) *--t = 0;
        if (!_stricmp(key, "line_energies_eV"))
            parse_numbers(S, ln, val, S->lineE, S->lineEs, &S->nlineE);
        else if (!_stricmp(key, "opacity_energies_keV"))
            parse_numbers(S, ln, val, S->opE, S->opEs, &S->nopE);
        else if (!_stricmp(key, "frames_factor") || !_stricmp(key, "column3_factor") ||
                 !_stricmp(key, "active_min_R1_um") || !_stricmp(key, "active_min_ne")) {
            char *end;
            double v = strtod(val, &end);
            while (*end == ' ' || *end == '\t') end++;
            if (end == val || *end) seterr(S, "settings.txt line %d: %s \"%s\" is not a number", ln, key, val);
            else if (!_stricmp(key, "frames_factor")) S->factor = v;
            else if (!_stricmp(key, "column3_factor")) S->col3 = v;
            else if (!_stricmp(key, "active_min_R1_um")) S->min_R1 = v;
            else S->min_ne = v;
        } else if (!_stricmp(key, "lsf")) {
            if (S->nlsf >= MAXLSF) { seterr(S, "settings.txt line %d: more than %d lsf lines", ln, MAXLSF); continue; }
            Lsf *c = &S->lsf[S->nlsf];
            memset(c, 0, sizeof *c);
            c->lineno = ln;
            int used = 0;
            if (sscanf(val, "%lf %lf %lf %lf %lf %lf %lf %lf %n", &c->emin, &c->emax, &c->amp[0], &c->sig[0],
                       &c->amp[1], &c->sig[1], &c->amp[2], &c->sig[2], &used) < 8) used = -1;
            else if (val[used]) {
                int u2 = 0;
                if (sscanf(val + used, "%lf %n", &c->shift, &u2) < 1 || val[used + u2]) used = -1;
            }
            if (used < 0) {
                seterr(S, "settings.txt line %d: lsf needs 8 numbers: Emin Emax amp0 sigma0 amp2 sigma2 ampP sigmaP"
                          " (and optionally a 9th: energy shift of the model, eV)", ln);
                continue;
            }
            if (!(c->emax > c->emin)) { seterr(S, "settings.txt line %d: lsf Emax must be > Emin", ln); continue; }
            int bad = 0;
            for (int k = 0; k < 3; k++) if (!(c->sig[k] > 0) || c->amp[k] < 0) bad = 1;
            if (bad || !(c->amp[0] + c->amp[1] + c->amp[2] > 0)) {
                seterr(S, "settings.txt line %d: lsf sigmas must be > 0, amps >= 0", ln);
                continue;
            }
            S->nlsf++;
        } else if (!_stricmp(key, "section")) {
            if (S->nsec >= MAXSEC) { seterr(S, "settings.txt line %d: more than %d sections", ln, MAXSEC); continue; }
            Section *c = &S->sec[S->nsec];
            memset(c, 0, sizeof *c);
            c->lineno = ln;
            char kind[16]; int used = 0;
            if (sscanf(val, "%lf %lf %15s %lf %n", &c->emin, &c->emax, kind, &c->w, &used) < 4) {
                seterr(S, "settings.txt line %d: section needs: Emin Emax kind width", ln);
                continue;
            }
            c->kind = -1;
            for (int q = 0; q < 4; q++) if (!_stricmp(kind, KIND_NAME[q])) c->kind = q;
            if (c->kind < 0) { seterr(S, "settings.txt line %d: unknown kind \"%s\" (gauss, lorentz, box, formula)", ln, kind); continue; }
            if (!(c->emax > c->emin)) { seterr(S, "settings.txt line %d: Emax must be > Emin", ln); continue; }
            if (!(c->w > 0)) { seterr(S, "settings.txt line %d: width must be > 0", ln); continue; }
            const char *rest = val + used;
            if (c->kind == K_FORMULA) {
                if (!*rest) { seterr(S, "settings.txt line %d: formula is missing after H", ln); continue; }
                snprintf(c->text, sizeof c->text, "%s", rest);
                if (!ex_compile(&c->ex, c->text)) {
                    seterr(S, "settings.txt line %d: formula \"%s\": %s", ln, c->text, c->ex.err);
                    continue;
                }
            } else if (*rest) {
                seterr(S, "settings.txt line %d: extra text \"%s\" ignored", ln, rest);
            }
            section_prepare(S, c);
            if (c->norm > 0) S->nsec++;
        } else {
            seterr(S, "settings.txt line %d: unknown key \"%s\"", ln, key);
        }
    }
    for (int a = 0; a < S->nsec; a++)
        for (int b = a + 1; b < S->nsec; b++)
            if (S->sec[a].emin < S->sec[b].emax && S->sec[b].emin < S->sec[a].emax)
                seterr(S, "settings.txt lines %d and %d: sections overlap; in the overlap the first one is used",
                       S->sec[a].lineno, S->sec[b].lineno);
    free_lines(&L);
}

static void settings_out(FILE *f, const Settings *S)
{
    fprintf(f, "Settings (settings.txt)%s\n", S->found ? "" : ": file was missing, a template was written; defaults used");
    fprintf(f, "  line_energies_eV     ");
    if (!S->nlineE) fprintf(f, " (none)");
    for (int i = 0; i < S->nlineE; i++) fprintf(f, " %s", S->lineEs[i]);
    fprintf(f, "\n  opacity_energies_keV ");
    if (!S->nopE) fprintf(f, " (none)");
    for (int i = 0; i < S->nopE; i++) fprintf(f, " %s", S->opEs[i]);
    fprintf(f, "\n  active_min_R1_um      %s\n  active_min_ne         %s", num(S->min_R1), num(S->min_ne));
    fprintf(f, "\n  frames_factor         %s\n", num(S->factor));
    fprintf(f, "  column3_factor        %s\n", num(S->col3));
    if (!S->nsec) fprintf(f, "  sections              (none: Spektrum.dat = YieFr1 * frames_factor)\n");
    for (int i = 0; i < S->nsec; i++) {
        const Section *c = &S->sec[i];
        fprintf(f, "  section %d: %s - %s eV  %s ", i + 1, num(c->emin), num(c->emax), KIND_NAME[c->kind]);
        if (c->kind == K_FORMULA) fprintf(f, "f(x) = %s on [-%s, %s] eV", c->text, num(c->w), num(c->w));
        else fprintf(f, "%s %s eV, window +-%s eV", c->kind == K_BOX ? "width" : "FWHM", num(c->w), num(c->H));
        fprintf(f, "\n");
    }
    for (int i = 0; i < S->nlsf; i++) {
        const Lsf *c = &S->lsf[i];
        fprintf(f, "  lsf %d: %s - %s keV  amp/sigma[keV]: %s/%s  %s/%s  %s/%s", i + 1, num(c->emin), num(c->emax),
                num(c->amp[0]), num(c->sig[0]), num(c->amp[1]), num(c->sig[1]), num(c->amp[2]), num(c->sig[2]));
        if (c->shift != 0) fprintf(f, "  model shift %+g eV", c->shift);
        fprintf(f, "\n");
    }
    if (S->err[0]) fprintf(f, "  Problems in settings.txt:\n%s", S->err);
}

/* ------------------------------------------------- numeric table files */

/* Data lines of a Code2 table: lines whose first token is a number.
   Returns rows; v[r*nc + c] for c < nc; lines with fewer numbers are skipped. */
typedef struct { int nr, nc; double *v; int bad; } Table;

/* strtod for a data value; a word such as "Info" (read by strtod as inf) is not a number */
static double data_num(const char *s, char **end)
{
    const char *p = s;
    while (*p == ' ' || *p == '\t') p++;
    const char *q = p;
    if (*q == '-' || *q == '+') q++;
    if (!(isdigit((unsigned char)*q) || (*q == '.' && isdigit((unsigned char)q[1])))) { *end = (char *)s; return 0; }
    return strtod(p, end);
}

static int read_table(const wchar_t *path, int nc, Table *T)
{
    T->nr = 0; T->nc = nc; T->v = NULL; T->bad = 0;
    Lines L;
    if (!read_lines(path, &L)) return 0;
    T->v = malloc((size_t)(L.n + 1) * nc * sizeof(double));
    for (int i = 0; i < L.n; i++) {
        const char *p = L.line[i];
        char *end;
        double x = data_num(p, &end);
        if (end == p) continue;                   /* header */
        double *r = T->v + (size_t)T->nr * nc;
        r[0] = x;
        int c = 1;
        for (; c < nc; c++) {
            p = end;
            r[c] = data_num(p, &end);
            if (end == p) break;
        }
        if (c < nc) { T->bad++; continue; }
        T->nr++;
    }
    free_lines(&L);
    return 1;
}

static int same_energy(double a, double b) { return fabs(a - b) <= 1e-9 * (fabs(b) > 1 ? fabs(b) : 1); }

/* ---------------------------------------------------- per-run computations */

typedef struct {
    int ok;
    double ti;                /* time step whose ti < tiInf <= ti + tstep [s] */
    double R[3];              /* [um] */
    double ni[NZONE];         /* element #1 [i/cc] */
    double V[NZONE];          /* BS, core, capsule [cm3] */
    double FrL;               /* frame duration [s] */
    double ne[NZONE];         /* electron density at ti from ...Info.dat [e/cc], < 0 unknown */
    int active[NZONE];        /* zone counts as active plasma (for the short tables) */
    char why[NZONE][120];     /* why the zone is (in)active */
    char note[200];
} AtInf;

/* Electron density "Dene" of each zone at the time step ti from BSinfo.dat,
   CoreInfo.dat, CapInfo.dat (one row per time step, time "tiPS" in ps) */
static void zone_ne(const wchar_t *dir, AtInf *A)
{
    static const wchar_t *FILE_W[NZONE] = {L"BSinfo.dat", L"CoreInfo.dat", L"CapInfo.dat"};
    for (int z = 0; z < NZONE; z++) {
        A->ne[z] = -1;
        wchar_t p[MAX_PATH * 2];
        swprintf(p, MAX_PATH * 2, L"%ls\\%ls", dir, FILE_W[z]);
        Lines L;
        if (!read_lines(p, &L)) continue;
        int ct = -1, cn = -1;
        double best = 1e300;
        for (int i = 0; i < L.n; i++) {
            char buf[512];
            snprintf(buf, sizeof buf, "%s", L.line[i]);
            char *tok[64]; int nt = 0;
            for (char *t = strtok(buf, " \t"); t && nt < 64; t = strtok(NULL, " \t")) tok[nt++] = t;
            if (ct < 0) {                                   /* header */
                for (int k = 0; k < nt; k++) {
                    if (!_stricmp(tok[k], "tiPS")) ct = k;
                    if (!_stricmp(tok[k], "Dene")) cn = k;
                }
                if (ct < 0 || cn < 0) ct = cn = -1;
                continue;
            }
            if (nt <= ct || nt <= cn) continue;
            char *e1, *e2;
            double t = data_num(tok[ct], &e1), ne = data_num(tok[cn], &e2);
            if (e1 == tok[ct] || e2 == tok[cn]) continue;
            double d = fabs(t - A->ti * 1e12);
            if (d < best) { best = d; A->ne[z] = ne; }
        }
        free_lines(&L);
    }
}

/* Short tables: BS is not active if R1 < min_R1 (whatever its density);
   core and capsule are not active if ne < min_ne. */
static void zone_activity(AtInf *A, double min_R1, double min_ne)
{
    static const char *INFO[NZONE] = {"BSinfo.dat", "CoreInfo.dat", "CapInfo.dat"};
    for (int z = 0; z < NZONE; z++) {
        A->active[z] = 1;
        A->why[z][0] = 0;
    }
    if (!A->ok) { for (int z = 0; z < NZONE; z++) snprintf(A->why[z], 120, "R, ne unknown"); return; }
    if (A->R[0] < min_R1) { A->active[0] = 0; snprintf(A->why[0], 120, "R1 = %s um < %s um", num(A->R[0]), num(min_R1)); }
    else snprintf(A->why[0], 120, "R1 = %s um", num(A->R[0]));
    for (int z = 1; z < NZONE; z++) {
        if (A->ne[z] < 0) snprintf(A->why[z], 120, "ne unknown (no %s), kept", INFO[z]);
        else if (A->ne[z] < min_ne) { A->active[z] = 0; snprintf(A->why[z], 120, "ne = %s < %s e/cc", num(A->ne[z]), num(min_ne)); }
        else snprintf(A->why[z], 120, "ne = %s e/cc", num(A->ne[z]));
    }
}

static void at_tiInf(const Params *P, AtInf *A)
{
    memset(A, 0, sizeof *A);
    A->FrL = P->FrL;
    for (int z = 0; z < NZONE; z++) A->ne[z] = -1;
    double ts = P->tstep > P->FrL / 10 ? P->FrL / 10 : P->tstep;
    ts *= (1. - 1.e-7);                            /* as Code2 does */
    if (!(ts > 0)) { snprintf(A->note, sizeof A->note, "tstep <= 0"); return; }
    double tf = P->strt, ti;
    long n = 0;
    for (;;) {
        ti = tf; tf = ti + ts;
        if (ti >= P->stop || ++n > 100000000L) {
            snprintf(A->note, sizeof A->note, "tiInf = %s ps is not reached before Stop time %s ps",
                     num(P->tiInf * 1e12), num(P->stop * 1e12));
            return;
        }
        if (ti < P->tiInf && P->tiInf <= tf) break;
    }
    A->ti = ti;
    int i = -1;
    for (int k = 0; k < NTP - 1; k++) if (P->t[k] <= ti && ti < P->t[k + 1]) i = k;
    if (i < 0) { snprintf(A->note, sizeof A->note, "ti = %s ps is outside the t-points", num(ti * 1e12)); return; }
    double fr = (ti - P->t[i]) / (P->t[i + 1] - P->t[i]);
#define LIN(a) ((a)[i] + ((a)[i + 1] - (a)[i]) * fr)
    for (int j = 0; j < 3; j++) A->R[j] = LIN(P->R[j]);
    for (int z = 0; z < NZONE; z++) A->ni[z] = LIN(P->ni[z][0]);
#undef LIN
    double c = 4.0 / 3.0 * 3.14159265358979323846, r[3];
    for (int j = 0; j < 3; j++) r[j] = A->R[j] * 1e-4;   /* um -> cm */
    A->V[0] = c * r[0] * r[0] * r[0];                     /* BS: sphere R1 (not times Nbs) */
    A->V[1] = c * r[1] * r[1] * r[1];                     /* core: sphere R2 */
    A->V[2] = c * (r[2] * r[2] * r[2] - r[1] * r[1] * r[1]);   /* capsule: V3 - V2 */
    A->ok = 1;
}

/* 1. BROADENING: lines of ...LineInfo.dat with hvCeV equal to the given energies */
static void table_broadening(FILE *f, const wchar_t *dir, const Settings *S, const char *num_label,
                             const int *act)
{
    static const wchar_t *FILE_W[3] = {L"CorLineInfo.dat", L"BSsLineInfo.dat", L"CapLineInfo.dat"};
    static const char *FILE_A[3] = {"CorLineInfo.dat", "BSsLineInfo.dat", "CapLineInfo.dat"};
    static const char *ZN[3] = {"core", "BS", "capsule"};
    static const int ZONE[3] = {1, 0, 2};
    fprintf(f, "%s BROADENING (FWHM [eV]); hvCeV [eV] as entered in settings.txt\n", num_label);
    if (!S->nlineE) { fprintf(f, "  no energies given (line_energies_eV in settings.txt)\n\n"); return; }
    for (int q = 0; q < 3; q++) {
        if (act && !act[ZONE[q]]) continue;
        wchar_t p[MAX_PATH * 2];
        swprintf(p, MAX_PATH * 2, L"%ls\\%ls", dir, FILE_W[q]);
        fprintf(f, "\n  %s (%s)\n", FILE_A[q], ZN[q]);
        Lines L;
        if (!read_lines(p, &L)) { fprintf(f, "  file not found\n"); continue; }
        /* The numeric columns at the end of a line are named in the header after
           the last "Lower": "Gauss Baranger Lorentz Voigt PopUpper flu" in older
           Code2, "viaTi via3D Baranger Lorentz Voigt PopUpper flu" in newer. */
        char hbuf[512], *hname[40];
        int nh = 0, K = 0;
        for (int i = 0; i < L.n && i < 20; i++) {
            if (!stristr(L.line[i], "hvCeV")) continue;
            snprintf(hbuf, sizeof hbuf, "%s", L.line[i]);
            char *ht[80]; int n = 0, last_lower = -1;
            for (char *t = strtok(hbuf, " \t"); t && n < 80; t = strtok(NULL, " \t")) ht[n++] = t;
            for (int k = 0; k < n; k++) if (!_stricmp(ht[k], "Lower")) last_lower = k;
            if (last_lower >= 0)
                for (int k = last_lower + 1; k < n && nh < 40; k++) hname[nh++] = ht[k];
            break;
        }
        K = nh;
        if (K < 3) { fprintf(f, "  header line with column names (hvCeV ... Lower ...) not found\n"); free_lines(&L); continue; }
        int show[40], ns = 0;                       /* all named columns except Baranger */
        for (int k = 0; k < K; k++) if (_stricmp(hname[k], "Baranger")) show[ns++] = k;
        fprintf(f, "  %10s", "hvCeV");
        for (int k = 0; k < ns; k++) fprintf(f, " %9s", hname[show[k]]);
        fprintf(f, " %4s %10s   %s\n", "SpS", "Lambda(A)", "Upper -> Lower");
        for (int e = 0; e < S->nlineE; e++) {
            int found = 0;
            for (int i = 0; i < L.n; i++) {
                const char *s = L.line[i];
                char *end;
                double hv = data_num(s, &end);
                if (end == s || !same_energy(S->lineE[e], hv)) continue;
                /* tokens: hv ChE SpS Lambda  <upper/lower text>  K named numeric columns */
                char buf[512];
                snprintf(buf, sizeof buf, "%s", s);
                char *tok[80]; int nt = 0;
                for (char *t = strtok(buf, " \t"); t && nt < 80; t = strtok(NULL, " \t")) tok[nt++] = t;
                if (nt < 4 + K + 2) continue;
                char tr[256] = "";
                size_t tl = 0;
                for (int k = 4; k < nt - K && tl + 40 < sizeof tr; k++) {
                    int lower_start = k > 4 && tok[k][strlen(tok[k]) - 1] == '=';
                    tl += snprintf(tr + tl, sizeof tr - tl, "%s%s", k == 4 ? "" : lower_start ? " -> " : " ", tok[k]);
                }
                fprintf(f, "  %10s", tok[0]);
                for (int k = 0; k < ns; k++) fprintf(f, " %9s", tok[nt - K + show[k]]);
                fprintf(f, " %4s %10s   %s\n", tok[2], tok[3], tr);
                found++;
            }
            if (!found) fprintf(f, "  %10s  not found\n", S->lineEs[e]);
        }
        free_lines(&L);
    }
    fprintf(f, "\n");
}

/* 2. LOSSES: integrals of emisFB, emisBB, emisFF, emiTot over hv */
static void table_losses(FILE *f, const wchar_t *dir, const AtInf *A, const Table *eff, const int *act)
{
    static const wchar_t *FILE_W[3] = {L"BSemiAbso.dat", L"CAPemiAbso.dat", L"COREemiAbso.dat"};
    static const char *ROW[3] = {"BS", "CAP", "CORE"};
    static const int ZONE[3] = {0, 2, 1};            /* row -> zone index BS, core, capsule */
    double I[3][4] = {{0}};
    int have[3] = {0}, used_eff = 0;
    char miss[200] = "";
    const double FOURPI = 4 * 3.14159265358979323846;
    for (int q = 0; q < 3; q++) {
        wchar_t p[MAX_PATH * 2];
        swprintf(p, MAX_PATH * 2, L"%ls\\%ls", dir, FILE_W[q]);
        Table T;
        if (!read_table(p, 9, &T) || T.nr < 2) {
            snprintf(miss + strlen(miss), sizeof miss - strlen(miss), " %s", utf8(FILE_W[q]));
            free(T.v);
            continue;
        }
        /* hvKeV in ...emiAbso.dat has 4 decimals only: that is coarse for the fine
           grid near the spectral window. EffSpIns.dat has the same grid with 5 decimals. */
        int use_eff = eff && eff->nr == T.nr;
        for (int i = 0; use_eff && i < T.nr; i++)
            if (fabs(eff->v[(size_t)i * eff->nc] - T.v[(size_t)i * 9]) > 0.6e-4) use_eff = 0;
        if (use_eff) used_eff++;
        for (int i = 0; i + 1 < T.nr; i++) {
            double e0 = use_eff ? eff->v[(size_t)i * eff->nc] : T.v[(size_t)i * 9];
            double e1 = use_eff ? eff->v[(size_t)(i + 1) * eff->nc] : T.v[(size_t)(i + 1) * 9];
            double dE = (e1 - e0) * 1e3;                         /* keV -> eV */
            for (int c = 0; c < 4; c++)
                I[q][c] += 0.5 * dE * (T.v[(size_t)i * 9 + 1 + c] + T.v[(size_t)(i + 1) * 9 + 1 + c]);
        }
        have[q] = 1;                                              /* I = integral [W/cc/sr] */
        free(T.v);
    }
    fprintf(f, "2. LOSSES from ...emiAbso.dat: integral over all hv (trapezoids, dhv in eV) of emisFB, emisBB,\n"
               "   emisFF, emiTot [W/cc/sr/eV] -> [W/cc/sr]\n");
    if (miss[0]) fprintf(f, "  files not found or empty:%s\n", miss);
    if (used_eff) fprintf(f, "  hv grid taken from EffSpIns.dat (same grid, 5 decimals instead of 4)\n");
    fprintf(f, "  %-6s %12s %12s %12s %12s %14s\n", "Zone", "emisFB", "emisBB", "emisFF", "emiTot", "Volume[cm3]");
    int any = 0;
    for (int q = 0; q < 3; q++) {
        if (act && !act[ZONE[q]]) continue;
        fprintf(f, "  %-6s", ROW[q]);
        for (int c = 0; c < 4; c++)
            if (have[q]) fprintf(f, " %12.4E", I[q][c]); else fprintf(f, " %12s", "-");
        if (A->ok) fprintf(f, " %14.4E\n", A->V[ZONE[q]]); else fprintf(f, " %14s\n", "-");
        if (have[q]) any = 1;
    }
    fprintf(f, "  Energy per frame [J] = integral * 4pi * Volume * FrL  (FrL = %s ps, frame duration)\n",
            num(A->FrL * 1e12));
    if (!A->ok) { fprintf(f, "  not available: zone volumes unknown (%s)\n\n", A->note); return; }
    fprintf(f, "  %-6s %12s %12s %12s %12s\n", "Zone", "emisFB", "emisBB", "emisFF", "emiTot");
    double tot[4] = {0};
    for (int q = 0; q < 3; q++) {
        if (act && !act[ZONE[q]]) continue;
        fprintf(f, "  %-6s", ROW[q]);
        for (int c = 0; c < 4; c++) {
            double J = I[q][c] * FOURPI * A->V[ZONE[q]] * A->FrL;
            if (have[q]) { tot[c] += J; fprintf(f, " %12.4E", J); } else fprintf(f, " %12s", "-");
        }
        fprintf(f, "\n");
    }
    fprintf(f, "  %-6s", "TOTAL");
    for (int c = 0; c < 4; c++)
        if (any) fprintf(f, " %12.4E", tot[c]); else fprintf(f, " %12s", "-");
    fprintf(f, "\n\n");
}

/* 5. OPACITY: rows of EffSpIns.dat with hvKeV equal to the given energies */
static void table_opacity(FILE *f, const Table *eff, const Settings *S, const int *act)
{
    static const char *COL[NZONE] = {"abRbs", "abRcore", "abR3mR2"};   /* zone BS, core, capsule */
    fprintf(f, "5. OPACITY from EffSpIns.dat; hvKeV [keV] as entered in settings.txt\n");
    if (!S->nopE) { fprintf(f, "  no energies given (opacity_energies_keV in settings.txt)\n\n"); return; }
    if (!eff) { fprintf(f, "  EffSpIns.dat not found or empty\n\n"); return; }
    fprintf(f, "  %10s", "hvKeV");
    for (int z = 0; z < NZONE; z++) if (!act || act[z]) fprintf(f, " %11s", COL[z]);
    fprintf(f, "\n");
    for (int e = 0; e < S->nopE; e++) {
        int found = 0;
        for (int i = 0; i < eff->nr; i++) {
            const double *r = eff->v + (size_t)i * eff->nc;
            if (!same_energy(S->opE[e], r[0])) continue;
            fprintf(f, "  %10.5f", r[0]);
            for (int z = 0; z < NZONE; z++) if (!act || act[z]) fprintf(f, " %11.4E", r[4 + z]);
            fprintf(f, "\n");
            found++;
        }
        if (!found) fprintf(f, "  %10s  not found\n", S->opEs[e]);
    }
    fprintf(f, "\n");
}

/* 6. Number of ions of element #1 */
static void table_ions(FILE *f, const Params *P, const AtInf *A, const int *act)
{
    fprintf(f, "6. NUMBER OF IONS of %s (element #1) = ni * zone volume\n", elname(P, 0));
    if (!A->ok) { fprintf(f, "  not available: %s\n\n", A->note); return; }
    fprintf(f, "  R1 = %s um, R2 = %s um, R3 = %s um\n", num(A->R[0]), num(A->R[1]), num(A->R[2]));
    fprintf(f, "  V(BS) = sphere R1 (not times Nbs), V(CORE) = sphere R2, V(CAP) = V(sphere R3) - V(sphere R2)\n");
    fprintf(f, "  %-6s %14s %14s %14s\n", "Zone", "ni [i/cc]", "Volume [cm3]", "N ions");
    static const char *ROW[3] = {"BS", "CAP", "CORE"};
    static const int ZONE[3] = {0, 2, 1};
    double tot = 0;
    for (int q = 0; q < 3; q++) {
        int z = ZONE[q];
        if (act && !act[z]) continue;
        double N = A->ni[z] * A->V[z];
        tot += N;
        fprintf(f, "  %-6s %14.4E %14.4E %14.4E\n", ROW[q], A->ni[z], A->V[z], N);
    }
    fprintf(f, "  %-6s %14s %14s %14.4E\n\n", "TOTAL", "", "", tot);
}

/* ------------------------------------------- LSF convolution on intervals */

typedef struct {
    int ok, n;                /* n = points of Frames.dat inside the interval */
    double A0, Ain, Aall;     /* areas before, after "inside only", after "whole spectrum" (before scaling) */
    char file[400];           /* written file name (UTF-8) */
    char err[160];
    double *E, *cin, *call;   /* the written curves (n points), kept for the comparison with experiment */
} LsfRes;

static void lsf_free(LsfRes *R)
{
    for (int q = 0; q < MAXLSF; q++) { free(R[q].E); free(R[q].cin); free(R[q].call); R[q].E = R[q].cin = R[q].call = NULL; }
}

static double lsf_kernel(const Lsf *c, double x)      /* x [keV], normalized to 1 */
{
    double s = 0, a = 0;
    for (int k = 0; k < 3; k++) {
        s += c->amp[k] / (2.5066282746310002 * c->sig[k]) * exp(-0.5 * x * x / (c->sig[k] * c->sig[k]));
        a += c->amp[k];
    }
    return s / a;
}

/* integral of K(x - Ec) * y(x) dx over [lo, hi] (and |x - Ec| <= H); y linear between points */
static double lsf_conv(const Lsf *c, const double *E, const double *y, int n, double Ec, double lo, double hi,
                       double H, double h)
{
    double a0 = Ec - H > lo ? Ec - H : lo, b0 = Ec + H < hi ? Ec + H : hi, sum = 0;
    if (b0 <= a0) return 0;
    int a = 0, b = n - 1;
    while (b - a > 1) { int m = (a + b) / 2; if (E[m] <= a0) a = m; else b = m; }
    for (int j = a; j + 1 < n && E[j] < b0; j++) {
        double x0 = E[j] > a0 ? E[j] : a0, x1 = E[j + 1] < b0 ? E[j + 1] : b0;
        if (x1 <= x0) continue;
        int m = (int)ceil((x1 - x0) / h);
        if (m < 1) m = 1;
        double dx = (x1 - x0) / m, de = E[j + 1] - E[j];
        for (int k = 0; k < m; k++) {
            double x = x0 + (k + 0.5) * dx;
            sum += lsf_kernel(c, x - Ec) * (y[j] + (y[j + 1] - y[j]) * (x - E[j]) / de) * dx;
        }
    }
    return sum;
}

static double trap(const double *E, const double *y, int i0, int i1)
{
    double s = 0;
    for (int i = i0; i < i1; i++) s += 0.5 * (E[i + 1] - E[i]) * (y[i] + y[i + 1]);
    return s;
}

/* For every lsf interval: YieFr1 * frames_factor * column3_factor, convolved two ways,
   both scaled to the area before convolution -> results\<run>_LSF_<Emin>-<Emax>.dat */
static void do_lsf(const wchar_t *frpath, const wchar_t *resdir, const wchar_t *run, const Settings *S, LsfRes *R)
{
    lsf_free(R);
    memset(R, 0, MAXLSF * sizeof *R);
    if (!S->nlsf) return;
    Table T;
    if (!read_table(frpath, 2, &T) || T.nr < 2) {
        for (int q = 0; q < S->nlsf; q++) snprintf(R[q].err, sizeof R[q].err, "Frames.dat has no data");
        free(T.v);
        return;
    }
    int n = T.nr;
    double mult = S->factor * S->col3;
    double *E = malloc(n * sizeof(double)), *y = malloc(n * sizeof(double));
    for (int i = 0; i < n; i++) { E[i] = T.v[2 * i]; y[i] = T.v[2 * i + 1] * mult; }
    free(T.v);
    for (int q = 0; q < S->nlsf; q++) {
        const Lsf *c = &S->lsf[q];
        LsfRes *r = &R[q];
        int i0 = -1, i1 = -1;
        for (int i = 0; i < n; i++)
            if (E[i] >= c->emin && E[i] <= c->emax) { if (i0 < 0) i0 = i; i1 = i; }
        if (i0 < 0 || i1 - i0 < 1) {
            snprintf(r->err, sizeof r->err, "interval %s - %s keV is outside Frames.dat (%s - %s keV)",
                     num(c->emin), num(c->emax), num(E[0]), num(E[n - 1]));
            continue;
        }
        r->n = i1 - i0 + 1;
        double smax = c->sig[0], smin = c->sig[0];
        for (int k = 1; k < 3; k++) { if (c->sig[k] > smax) smax = c->sig[k]; if (c->sig[k] < smin) smin = c->sig[k]; }
        double H = 6 * smax, h = smin / 10;
        double *cin = malloc(r->n * sizeof(double)), *call = malloc(r->n * sizeof(double));
        for (int i = i0; i <= i1; i++) {
            cin[i - i0]  = lsf_conv(c, E, y, n, E[i], E[i0], E[i1], H, h);   /* spectrum outside = 0 */
            call[i - i0] = lsf_conv(c, E, y, n, E[i], E[0], E[n - 1], H, h); /* whole spectrum */
        }
        r->A0 = trap(E, y, i0, i1);
        r->Ain = trap(E + i0, cin, 0, r->n - 1);
        r->Aall = trap(E + i0, call, 0, r->n - 1);
        double fin = r->Ain != 0 ? r->A0 / r->Ain : 0, fall = r->Aall != 0 ? r->A0 / r->Aall : 0;
        char lo[32], hi[32];
        snprintf(lo, sizeof lo, "%s", num(c->emin));
        snprintf(hi, sizeof hi, "%s", num(c->emax));
        wchar_t p[MAX_PATH * 2];
        swprintf(p, MAX_PATH * 2, L"%ls\\%ls_LSF_%hs-%hs.dat", resdir, run, lo, hi);
        snprintf(r->file, sizeof r->file, "%s_LSF_%s-%s.dat", utf8(run), lo, hi);
        FILE *f = _wfopen(p, L"w");
        if (!f) { snprintf(r->err, sizeof r->err, "cannot write %s", r->file); free(cin); free(call); continue; }
        char ylab[40];
        snprintf(ylab, sizeof ylab, "YieFr1x%s", num(mult));
        fprintf(f, "   hvKeV    %12s     conv_in    conv_all\n", ylab);
        for (int i = i0; i <= i1; i++)
            fprintf(f, " %10.6f  %.4E  %.4E  %.4E\n", E[i], y[i], cin[i - i0] * fin, call[i - i0] * fall);
        fclose(f);
        r->ok = 1;
        r->E = malloc(r->n * sizeof(double));
        for (int i = 0; i < r->n; i++) { r->E[i] = E[i0 + i]; cin[i] *= fin; call[i] *= fall; }
        r->cin = cin; r->call = call;
    }
    free(E); free(y);
}

static void table_lsf(FILE *f, const Settings *S, const LsfRes *R)
{
    if (!S->nlsf) return;
    fprintf(f, "4a. LSF CONVOLUTION of YieFr1 * %s on intervals (lsf in settings.txt)\n", num(S->factor * S->col3));
    fprintf(f, "  conv_in:  only the points inside the interval are used (spectrum outside = 0)\n"
               "  conv_all: the spectrum outside the interval is used too\n"
               "  Both are multiplied by (area before) / (area after), so that the areas in the interval\n"
               "  are equal; the areas below are before this scaling [keV * YieFr1 units].\n");
    fprintf(f, "  %-15s %6s %12s %12s %12s %10s %10s   %s\n", "Interval [keV]", "points", "area before",
            "area conv_in", "area conv_all", "k_in", "k_all", "file");
    for (int q = 0; q < S->nlsf; q++) {
        const Lsf *c = &S->lsf[q];
        char iv[40];
        snprintf(iv, sizeof iv, "%s - %s", num(c->emin), num(c->emax));
        if (!R[q].ok) { fprintf(f, "  %-15s %s\n", iv, R[q].err[0] ? R[q].err : "not done"); continue; }
        fprintf(f, "  %-15s %6d %12.4E %12.4E %12.4E %10.6f %10.6f   results\\%s\n", iv, R[q].n, R[q].A0, R[q].Ain,
                R[q].Aall, R[q].A0 / R[q].Ain, R[q].A0 / R[q].Aall, R[q].file);
    }
    fprintf(f, "\n");
}

/* ------------------------------------------- comparison with experiment */

/* Experiment files: *experiment*.txt (any case) in the run folder; if there is none,
   in the exe folder. Two columns: photon energy [keV], intensity (same units as the
   LSF curves, i.e. YieFr1 * frames_factor * column3_factor). */
#define MAXEXP 8
typedef struct {
    wchar_t path[MAX_PATH * 2];
    char name[400];            /* file name, UTF-8 */
    char out[400];             /* written comparison file */
    char err[200];
    int ok, q, n, nout;        /* lsf interval used, points compared, points outside it */
    double lo, hi;             /* compared energy range */
    double rms_all, rms_in, mean_exp, rel_all, rel_in;
    double area_exp, area_mod, pk_exp, pk_mod, pk_exp_E, pk_mod_E;
    double k, rms_k, rel_k;    /* best scale of conv_all and the residual after it */
} ExpRes;

static int find_experiments(const wchar_t *dir, ExpRes *X, int nx)
{
    wchar_t pat[MAX_PATH * 2];
    swprintf(pat, MAX_PATH * 2, L"%ls\\*experiment*.txt", dir);
    WIN32_FIND_DATAW fd;
    HANDLE h = FindFirstFileW(pat, &fd);
    if (h == INVALID_HANDLE_VALUE) return nx;
    do {
        if (fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) continue;
        if (nx >= MAXEXP) break;
        memset(&X[nx], 0, sizeof X[nx]);
        swprintf(X[nx].path, MAX_PATH * 2, L"%ls\\%ls", dir, fd.cFileName);
        snprintf(X[nx].name, sizeof X[nx].name, "%s", utf8(fd.cFileName));
        nx++;
    } while (FindNextFileW(h, &fd));
    FindClose(h);
    return nx;
}

static double lin_at(const double *E, const double *y, int n, double x)
{
    int a = 0, b = n - 1;
    while (b - a > 1) { int m = (a + b) / 2; if (E[m] <= x) a = m; else b = m; }
    double de = E[b] - E[a];
    return de > 0 ? y[a] + (y[b] - y[a]) * (x - E[a]) / de : y[a];
}

/* Compares one experiment file with the LSF interval that overlaps it most;
   writes results\<run>_vs_<experiment name>.dat */
static void compare_experiment(ExpRes *X, const Settings *S, const LsfRes *R, const wchar_t *resdir,
                               const wchar_t *run)
{
    Table T;
    if (!read_table(X->path, 2, &T) || T.nr < 2) {
        snprintf(X->err, sizeof X->err, "no two-column data in the file");
        free(T.v);
        return;
    }
    double e0 = T.v[0], e1 = T.v[2 * (T.nr - 1)];
    if (e0 > e1) { double t = e0; e0 = e1; e1 = t; }
    int best = -1;
    double bo = 0;
    for (int q = 0; q < S->nlsf; q++) {
        if (!R[q].ok) continue;
        double a = R[q].E[0] > e0 ? R[q].E[0] : e0, b = R[q].E[R[q].n - 1] < e1 ? R[q].E[R[q].n - 1] : e1;
        if (b - a > bo) { bo = b - a; best = q; }
    }
    if (best < 0) {
        snprintf(X->err, sizeof X->err, "no lsf interval (done) overlaps the experiment range %s - %s keV",
                 num(e0), num(e1));
        free(T.v);
        return;
    }
    const LsfRes *r = &R[best];
    X->q = best;
    double lo = r->E[0], hi = r->E[r->n - 1];
    double d = S->lsf[best].shift / 1000;   /* model moved by +d keV: model(x) = conv(x - d) */
    double *xe = malloc(T.nr * sizeof(double)), *ye = malloc(T.nr * sizeof(double));
    double *mi = malloc(T.nr * sizeof(double)), *ma = malloc(T.nr * sizeof(double));
    int n = 0;
    for (int i = 0; i < T.nr; i++) {
        double x = T.v[2 * i];
        if (x < lo || x > hi) { X->nout++; continue; }
        /* same experiment points as without a shift; near the ends the model is taken at the end value */
        double xm = x - d < lo ? lo : x - d > hi ? hi : x - d;
        xe[n] = x; ye[n] = T.v[2 * i + 1];
        mi[n] = lin_at(r->E, r->cin, r->n, xm);
        ma[n] = lin_at(r->E, r->call, r->n, xm);
        n++;
    }
    free(T.v);
    if (n < 2) {
        snprintf(X->err, sizeof X->err, "fewer than 2 experiment points inside %s - %s keV", num(lo), num(hi));
        free(xe); free(ye); free(mi); free(ma);
        return;
    }
    X->n = n; X->lo = xe[0]; X->hi = xe[n - 1];
    double s_a = 0, s_i = 0, s_e = 0, s_me = 0, s_mm = 0;
    X->pk_exp = ye[0]; X->pk_exp_E = xe[0]; X->pk_mod = ma[0]; X->pk_mod_E = xe[0];
    for (int i = 0; i < n; i++) {
        s_a += (ma[i] - ye[i]) * (ma[i] - ye[i]);
        s_i += (mi[i] - ye[i]) * (mi[i] - ye[i]);
        s_e += ye[i];
        s_me += ma[i] * ye[i];
        s_mm += ma[i] * ma[i];
        if (ye[i] > X->pk_exp) { X->pk_exp = ye[i]; X->pk_exp_E = xe[i]; }
        if (ma[i] > X->pk_mod) { X->pk_mod = ma[i]; X->pk_mod_E = xe[i]; }
    }
    X->rms_all = sqrt(s_a / n);
    X->rms_in = sqrt(s_i / n);
    X->mean_exp = s_e / n;
    X->rel_all = X->mean_exp != 0 ? 100 * X->rms_all / X->mean_exp : 0;
    X->rel_in = X->mean_exp != 0 ? 100 * X->rms_in / X->mean_exp : 0;
    X->area_exp = trap(xe, ye, 0, n - 1);
    X->area_mod = trap(xe, ma, 0, n - 1);
    X->k = s_mm > 0 ? s_me / s_mm : 0;
    double s_k = 0;
    for (int i = 0; i < n; i++) s_k += (X->k * ma[i] - ye[i]) * (X->k * ma[i] - ye[i]);
    X->rms_k = sqrt(s_k / n);
    X->rel_k = X->mean_exp != 0 ? 100 * X->rms_k / X->mean_exp : 0;

    wchar_t stem[MAX_PATH], p[MAX_PATH * 2];
    const wchar_t *fn = wcsrchr(X->path, L'\\');
    wcsncpy(stem, fn ? fn + 1 : X->path, MAX_PATH - 1);
    stem[MAX_PATH - 1] = 0;
    wchar_t *dot = wcsrchr(stem, L'.');
    if (dot) *dot = 0;
    swprintf(p, MAX_PATH * 2, L"%ls\\%ls_vs_%ls.dat", resdir, run, stem);
    snprintf(X->out, sizeof X->out, "%s_vs_", utf8(run));
    snprintf(X->out + strlen(X->out), sizeof X->out - strlen(X->out), "%s.dat", utf8(stem));
    FILE *f = _wfopen(p, L"w");
    if (f) {
        fprintf(f, "   hvKeV    experiment     conv_in    conv_all  conv_all-exp\n");
        for (int i = 0; i < n; i++)
            fprintf(f, " %10.5f  %.5E  %.4E  %.4E  %.4E\n", xe[i], ye[i], mi[i], ma[i], ma[i] - ye[i]);
        fclose(f);
    } else {
        snprintf(X->out, sizeof X->out, "(cannot write)");
    }
    X->ok = 1;
    free(xe); free(ye); free(mi); free(ma);
}

static void table_experiment(FILE *f, const Settings *S, const ExpRes *X, int nx)
{
    if (!nx) return;
    fprintf(f, "4b. COMPARISON WITH EXPERIMENT (files *experiment*.txt: keV, intensity)\n"
               "  Model = LSF curves of 4a (YieFr1 * %s), linear interpolation to the experiment energies;\n"
               "  only experiment points inside the lsf interval are used.\n"
               "  RMS = sqrt(mean((model - exp)^2)), in the experiment units; %% = RMS / mean(exp) * 100.\n"
               "  k = best factor for conv_all (least squares), RMS(k*conv_all) = residual of the shape only.\n",
            num(S->factor * S->col3));
    for (int i = 0; i < nx; i++) {
        const ExpRes *x = &X[i];
        fprintf(f, "  Experiment: %s\n", x->name);
        if (!x->ok) { fprintf(f, "    not compared: %s\n", x->err); continue; }
        fprintf(f, "    lsf interval %s - %s keV; %d points compared (%s - %s keV), %d outside\n",
                num(S->lsf[x->q].emin), num(S->lsf[x->q].emax), x->n, num(x->lo), num(x->hi), x->nout);
        if (S->lsf[x->q].shift != 0)
            fprintf(f, "    model shifted by %+.2f eV before the comparison (9th number of the lsf line)\n",
                    S->lsf[x->q].shift);
        fprintf(f, "    mean experiment           %12.4E\n", x->mean_exp);
        fprintf(f, "    RMS conv_all - exp        %12.4E   (%.1f %%)\n", x->rms_all, x->rel_all);
        fprintf(f, "    RMS conv_in  - exp        %12.4E   (%.1f %%)\n", x->rms_in, x->rel_in);
        fprintf(f, "    area exp / conv_all       %12.4E / %.4E   model/exp = %.4f\n", x->area_exp, x->area_mod,
                x->area_exp != 0 ? x->area_mod / x->area_exp : 0);
        fprintf(f, "    peak exp                  %12.4E at %.5f keV\n", x->pk_exp, x->pk_exp_E);
        fprintf(f, "    peak conv_all             %12.4E at %.5f keV  (model/exp = %.4f, shift %+.1f eV)\n",
                x->pk_mod, x->pk_mod_E, x->pk_exp != 0 ? x->pk_mod / x->pk_exp : 0,
                (x->pk_mod_E - x->pk_exp_E) * 1000);
        fprintf(f, "    best k for conv_all       %12.4f   RMS(k*conv_all - exp) = %.4E  (%.1f %%)\n", x->k, x->rms_k,
                x->rel_k);
        fprintf(f, "    file: results\\%s\n", x->out);
    }
    fprintf(f, "\n");
}

/* 3+4. Frames.dat YieFr1 * factor, convolved by sections -> Spektrum.dat */
static int write_spektrum(const wchar_t *frpath, const wchar_t *outpath, const Settings *S, char *msg, size_t msz)
{
    Table T;
    if (!read_table(frpath, 2, &T) || T.nr < 2) { free(T.v); snprintf(msg, msz, "Frames.dat has no data"); return 0; }
    int n = T.nr;
    double *E = malloc(n * sizeof(double)), *y = malloc(n * sizeof(double)), *r = malloc(n * sizeof(double));
    for (int i = 0; i < n; i++) { E[i] = T.v[2 * i] * 1e3; y[i] = T.v[2 * i + 1] * S->factor; }
    free(T.v);
    int nconv = 0;
    for (int i = 0; i < n; i++) {
        const Section *s = NULL;
        for (int k = 0; k < S->nsec; k++)
            if (S->sec[k].emin <= E[i] && E[i] < S->sec[k].emax) { s = &S->sec[k]; break; }
        if (!s) { r[i] = y[i]; continue; }
        nconv++;
        double lo = E[i] - s->H, hi = E[i] + s->H, sum = 0, ksum = 0;
        /* first interval that may overlap: binary search for E[j] <= lo */
        int a = 0, b = n - 1;
        while (b - a > 1) { int m = (a + b) / 2; if (E[m] <= lo) a = m; else b = m; }
        for (int j = a; j + 1 < n && E[j] < hi; j++) {
            double x0 = E[j] > lo ? E[j] : lo, x1 = E[j + 1] < hi ? E[j + 1] : hi;
            if (x1 <= x0) continue;
            int m = (int)ceil((x1 - x0) / s->h);
            if (m < 1) m = 1;
            double dx = (x1 - x0) / m, de = E[j + 1] - E[j];
            for (int k = 0; k < m; k++) {
                double x = x0 + (k + 0.5) * dx;
                double yy = y[j] + (y[j + 1] - y[j]) * (x - E[j]) / de;   /* linear between points */
                double kv = kernel(s, x - E[i]);
                sum += kv * yy * dx;
                ksum += kv * dx;
            }
        }
        /* divide by the integral of K over the part of the window inside the data:
           = s->norm inside the spectrum, smaller near its ends (no false drop there) */
        r[i] = ksum > 0 ? sum / ksum : y[i];
    }
    FILE *f = _wfopen(outpath, L"w");
    if (!f) { snprintf(msg, msz, "cannot write"); free(E); free(y); free(r); return 0; }
    fprintf(f, "   hvKeV      Spektrum      x%s\n", num(S->col3));
    for (int i = 0; i < n; i++) fprintf(f, " %10.6f  %.4E  %.4E\n", E[i] / 1e3, r[i], r[i] * S->col3);
    fclose(f);
    snprintf(msg, msz, "%d points, %d of them convolved", n, nconv);
    free(E); free(y); free(r);
    return 1;
}

/* ----------------------------------------------------------- directories */

typedef struct { wchar_t name[MAX_PATH]; } Dir;

static int cmp_dir(const void *a, const void *b)
{
    return _wcsicmp(((const Dir *)a)->name, ((const Dir *)b)->name);
}

static int file_exists(const wchar_t *path, FILETIME *mtime, LONGLONG *size)
{
    WIN32_FILE_ATTRIBUTE_DATA d;
    if (!GetFileAttributesExW(path, GetFileExInfoStandard, &d)) return 0;
    if (d.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) return 0;
    if (mtime) *mtime = d.ftLastWriteTime;
    if (size) *size = ((LONGLONG)d.nFileSizeHigh << 32) | d.nFileSizeLow;
    return 1;
}

static const char *ftime_str(FILETIME ft)
{
    static char b[32];
    FILETIME lt; SYSTEMTIME st;
    FileTimeToLocalFileTime(&ft, &lt);
    FileTimeToSystemTime(&lt, &st);
    snprintf(b, sizeof b, "%04d-%02d-%02d %02d:%02d", st.wYear, st.wMonth, st.wDay, st.wHour, st.wMinute);
    return b;
}

/* Writes the first two columns of Frames.dat, keeping their alignment, and a
   third column = column 2 * col3 (header "x<col3>").
   Returns the number of data lines (header excluded), -1 if not readable. */
static int frames_out(FILE *f, const wchar_t *path, int *nonzero, double col3)
{
    Lines L;
    if (!read_lines(path, &L)) return -1;
    int ndata = 0;
    *nonzero = 0;
    for (int i = 0; i < L.n; i++) {
        const char *s = L.line[i], *p = s;
        while (*p == ' ' || *p == '\t') p++;
        if (!*p) continue;
        const char *a = p;
        while (*p && *p != ' ' && *p != '\t') p++;   /* column 1 */
        (void)a;
        while (*p == ' ' || *p == '\t') p++;
        const char *b = p;
        while (*p && *p != ' ' && *p != '\t') p++;   /* column 2 */
        if (f) {
            if (i == 0) fprintf(f, "%.*s  x%s\n", (int)(p - s), s, num(col3));
            else fprintf(f, "%.*s  %.4E\n", (int)(p - s), s, strtod(b, NULL) * col3);
        }
        if (i > 0) {
            ndata++;
            if (p > b && strtod(b, NULL) != 0) (*nonzero)++;
        }
    }
    free_lines(&L);
    return ndata;
}

static int own_console(void)
{
    DWORD pids[4];
    return GetConsoleProcessList(pids, 4) <= 1;
}

int wmain(void)
{
    SetConsoleOutputCP(CP_UTF8);

    wchar_t base[MAX_PATH], path[MAX_PATH * 2], resdir[MAX_PATH * 2];
    DWORD n = GetModuleFileNameW(NULL, base, MAX_PATH);
    if (n == 0 || n >= MAX_PATH) GetCurrentDirectoryW(MAX_PATH, base);
    else { wchar_t *s = wcsrchr(base, L'\\'); if (s) *s = 0; }

    swprintf(resdir, MAX_PATH * 2, L"%ls\\results", base);
    CreateDirectoryW(resdir, NULL);
    DWORD at = GetFileAttributesW(resdir);
    if (at == INVALID_FILE_ATTRIBUTES || !(at & FILE_ATTRIBUTE_DIRECTORY)) {
        con("Cannot create folder %s\n", utf8(resdir));
        if (own_console()) { con("Press Enter to close..."); getchar(); }
        return 1;
    }

    swprintf(path, MAX_PATH * 2, L"%ls\\log.txt", resdir);
    FILE *log = _wfopen(path, L"w");
    if (!log) {
        con("Cannot write %s\n", utf8(path));
        if (own_console()) { con("Press Enter to close..."); getchar(); }
        return 1;
    }

    /* Run folders are root\<name>. Normally root = the exe folder and the runs are
       its subfolders. If the exe lies in a run folder itself (Params2.inp or
       Frames.dat next to it), that folder is the only run: root = its parent. */
    static Dir dirs[4096];
    int nd = 0, single = 0;
    wchar_t root[MAX_PATH];
    wcscpy(root, base);
    {
        wchar_t a[MAX_PATH * 2], b[MAX_PATH * 2];
        swprintf(a, MAX_PATH * 2, L"%ls\\Params2.inp", base);
        swprintf(b, MAX_PATH * 2, L"%ls\\Frames.dat", base);
        wchar_t *s = wcsrchr(root, L'\\');
        if ((file_exists(a, NULL, NULL) || file_exists(b, NULL, NULL)) && s && s[1]) {
            single = 1;
            wcscpy(dirs[0].name, s + 1);
            *s = 0;
            if (wcslen(root) == 2 && root[1] == L':') wcscat(root, L"\\");   /* "C:" -> "C:\" */
            nd = 1;
        }
    }
    WIN32_FIND_DATAW fd;
    swprintf(path, MAX_PATH * 2, L"%ls\\*", base);
    HANDLE h = single ? INVALID_HANDLE_VALUE : FindFirstFileW(path, &fd);
    if (h != INVALID_HANDLE_VALUE) {
        do {
            if (!(fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY)) continue;
            if (!wcscmp(fd.cFileName, L".") || !wcscmp(fd.cFileName, L"..")) continue;
            if (!_wcsicmp(fd.cFileName, L"results")) continue;
            if (nd < 4096) wcscpy(dirs[nd++].name, fd.cFileName);
        } while (FindNextFileW(h, &fd));
        FindClose(h);
    }
    qsort(dirs, nd, sizeof dirs[0], cmp_dir);

    static Settings S;
    swprintf(path, MAX_PATH * 2, L"%ls\\settings.txt", base);
    read_settings(path, &S);

    SYSTEMTIME now; GetLocalTime(&now);
    fprintf(log, "CollectResults: Code2 results in %s\n", utf8(base));
    fprintf(log, "Date: %04d-%02d-%02d %02d:%02d\n", now.wYear, now.wMonth, now.wDay, now.wHour, now.wMinute);
    if (single) fprintf(log, "Params2.inp / Frames.dat lie next to the exe: this folder is one run\n\n");
    else fprintf(log, "Subfolders found: %d\n\n", nd);
    settings_out(log, &S);
    fprintf(log, "\n");
    if (single) con("Folder: %s\nOne run (this folder)\n", utf8(base));
    else con("Folder: %s\nSubfolders: %d\n", utf8(base), nd);
    if (!S.found) con("settings.txt not found: a template was written next to the exe, defaults used.\n");
    if (S.err[0]) con("Problems in settings.txt (see results\\log.txt):\n%s", S.err);
    con("\n");

    /* pass 1: short table; pass 2: details */
    static int status[4096];      /* 0 no Code2 files, 1 inputs only, 2 results */
    static Params P[4096];
    static int frames_n[4096], frames_nz[4096];
    static FILETIME frames_t[4096];
    int nres = 0;

    for (int d = 0; d < nd; d++) {
        wchar_t fr[MAX_PATH * 2], p2[MAX_PATH * 2], p1[MAX_PATH * 2];
        swprintf(fr, MAX_PATH * 2, L"%ls\\%ls\\Frames.dat", root, dirs[d].name);
        swprintf(p2, MAX_PATH * 2, L"%ls\\%ls\\Params2.inp", root, dirs[d].name);
        swprintf(p1, MAX_PATH * 2, L"%ls\\%ls\\Params1.inp", root, dirs[d].name);
        int has_fr = file_exists(fr, &frames_t[d], NULL);
        int has_p2 = file_exists(p2, NULL, NULL);
        memset(&P[d], 0, sizeof P[d]);
        if (has_p2) { read_params2(p2, &P[d]); read_params1(p1, &P[d]); }
        status[d] = has_fr ? 2 : has_p2 ? 1 : 0;
        if (has_fr) {
            frames_n[d] = frames_out(NULL, fr, &frames_nz[d], 0);
            /* Code2 creates Frames.dat at the start and fills it at the end */
            if (frames_n[d] <= 0) status[d] = 3;
            else nres++;
        }
    }

    fprintf(log, "Summary\n");
    fprintf(log, "  %-28s %-34s %-8s %-8s %s\n", "Subfolder", "Status", "Element", "Stop,ps", "Broadening");
    for (int d = 0; d < nd; d++) {
        const char *st = status[d] == 2 ? "results (Frames.dat)" :
                         status[d] == 3 ? "Frames.dat empty: running/stopped" :
                         status[d] == 1 ? "inputs only, no Frames.dat" : "not a Code2 run";
        char stop[16] = "", el[16] = "", br[16] = "";
        if (status[d] && P[d].ok) {
            snprintf(stop, sizeof stop, "%s", num(P[d].stop * 1e12));
            snprintf(el, sizeof el, "%s", elname(&P[d], 0));
            snprintf(br, sizeof br, "%s", P[d].dop_kind == 1 ? "TD [eV]" : P[d].dop_kind == 2 ? "u3D [cm/s]" : "?");
        }
        fprintf(log, "  %s %-34s %-8s %-8s %s\n", pad(utf8(dirs[d].name), 28), st, el, stop, br);
    }
    fprintf(log, "\nRuns with results: %d.  For each one results\\<subfolder>.txt is written.\n", nres);

    for (int d = 0; d < nd; d++) {
        char nm[2048];                   /* own copy: utf8() buffers are reused */
        snprintf(nm, sizeof nm, "%s", utf8(dirs[d].name));
        fprintf(log, "\n==================================================================\n");
        fprintf(log, "Subfolder: %s\n", nm);
        if (status[d] == 0) {
            fprintf(log, "No Frames.dat and no Params2.inp: not a Code2 run, skipped.\n");
            con("  %s not a Code2 run\n", pad(nm, 30));
            continue;
        }
        FILE *f = NULL;
        wchar_t outp[MAX_PATH * 2];
        if (status[d] == 2) {
            swprintf(outp, MAX_PATH * 2, L"%ls\\%ls.txt", resdir, dirs[d].name);
            f = _wfopen(outp, L"w");
            if (!f) fprintf(log, "ERROR: cannot write %s\n", utf8(outp));
            fprintf(log, "Frames.dat: %s, %d data lines, YieFr1 non-zero in %d of them\n",
                    ftime_str(frames_t[d]), frames_n[d], frames_nz[d]);
            if (frames_nz[d] == 0)
                fprintf(log, "WARNING: YieFr1 is zero everywhere (frame 1 not reached before Stop time?)\n");
            if (f) fprintf(log, "Written: results\\%s.txt\n", nm);
            con("  %s results -> results\\%s.txt\n", pad(nm, 30), nm);
        } else if (status[d] == 3) {
            fprintf(log, "Frames.dat (%s) has no data: Code2 fills it only at the end of the run,\n"
                         "so the run is still going or was stopped. No .txt written.\n",
                    ftime_str(frames_t[d]));
            con("  %s Frames.dat empty (running or stopped)\n", pad(nm, 30));
        } else {
            fprintf(log, "Params2.inp present, but no Frames.dat: run not started.\n");
            con("  %s inputs only, no Frames.dat\n", pad(nm, 30));
        }
        if (status[d] != 2) {        /* short note only */
            if (P[d].ok)
                fprintf(log, "Element %s, Stop time %s ps, broadening %s\n", elname(&P[d], 0),
                        num(P[d].stop * 1e12),
                        P[d].dop_kind == 2 ? "u3D [cm/s]" : P[d].dop_kind == 1 ? "TD [eV]" : "?");
            else if (P[d].err[0])
                fprintf(log, "%s\n", P[d].err);
            continue;
        }
        Out o = {{log, NULL}};        /* the log gets the full description */
        if (!P[d].ok) {
            const char *e = P[d].err[0] ? P[d].err : "no Params2.inp";
            out(&o, "Plasma parameters: not available (%s)\n", e);
        } else {
            params_out(&o, &P[d]);
        }
        if (P[d].warn[0]) fprintf(log, "Notes:\n%s", P[d].warn);
        if (f) {
            /* run file, made for reading by a program: name line, one
               "label  value" line per parameter at t1, then Frames.dat cols 1-2 */
            fprintf(f, "Code2 run: %s\n", nm);
            if (P[d].ok) params_t1_out(f, &P[d]);
            fprintf(f, "\n");
            wchar_t fr[MAX_PATH * 2];
            int nz;
            swprintf(fr, MAX_PATH * 2, L"%ls\\%ls\\Frames.dat", root, dirs[d].name);
            frames_out(f, fr, &nz, S.col3);
            fclose(f);
        }

        /* tables (tasks 1, 2, 5, 6) and Spektrum.dat (tasks 3, 4) */
        wchar_t rundir[MAX_PATH * 2], tp[MAX_PATH * 2];
        swprintf(rundir, MAX_PATH * 2, L"%ls\\%ls", root, dirs[d].name);
        AtInf A;
        if (P[d].ok) at_tiInf(&P[d], &A);
        else { memset(&A, 0, sizeof A); snprintf(A.note, sizeof A.note, "Params2.inp not read"); }
        Table effT, *eff = NULL;
        swprintf(tp, MAX_PATH * 2, L"%ls\\EffSpIns.dat", rundir);
        if (read_table(tp, 7, &effT) && effT.nr > 0) eff = &effT;
        if (A.ok) zone_ne(rundir, &A);
        zone_activity(&A, S.min_R1, S.min_ne);
        static LsfRes LR[MAXLSF];
        {
            wchar_t frl[MAX_PATH * 2];
            swprintf(frl, MAX_PATH * 2, L"%ls\\Frames.dat", rundir);
            do_lsf(frl, resdir, dirs[d].name, &S, LR);
            for (int q = 0; q < S.nlsf; q++)
                if (LR[q].ok) fprintf(log, "Written: results\\%s (%d points)\n", LR[q].file, LR[q].n);
                else fprintf(log, "LSF %s - %s keV not done: %s\n", num(S.lsf[q].emin), num(S.lsf[q].emax), LR[q].err);
        }
        static ExpRes XR[MAXEXP];
        int nx = find_experiments(rundir, XR, 0);
        if (!nx) nx = find_experiments(base, XR, 0);
        for (int i = 0; i < nx; i++) {
            compare_experiment(&XR[i], &S, LR, resdir, dirs[d].name);
            if (XR[i].ok) {
                fprintf(log, "Experiment %s: %d points, RMS conv_all - exp = %.4E (%.1f %% of mean exp)\n"
                             "Written: results\\%s\n", XR[i].name, XR[i].n, XR[i].rms_all, XR[i].rel_all, XR[i].out);
                con("      vs %s: RMS = %.4g (%.1f %%), area model/exp = %.3f\n", XR[i].name, XR[i].rms_all,
                    XR[i].rel_all, XR[i].area_exp != 0 ? XR[i].area_mod / XR[i].area_exp : 0);
            } else {
                fprintf(log, "Experiment %s not compared: %s\n", XR[i].name, XR[i].err);
                con("      vs %s: not compared (%s)\n", XR[i].name, XR[i].err);
            }
        }
        /* full tables, then the short ones with the active zones only */
        for (int shortv = 0; shortv < 2; shortv++) {
            const int *act = shortv ? A.active : NULL;
            swprintf(tp, MAX_PATH * 2, L"%ls\\%ls_tables%ls.txt", resdir, dirs[d].name, shortv ? L"_short" : L"");
            FILE *ft = _wfopen(tp, L"w");
            if (!ft) { fprintf(log, "ERROR: cannot write %s\n", utf8(tp)); continue; }
            fprintf(ft, "Code2 run: %s\n", nm);
            if (P[d].ok) {
                fprintf(ft, "Run parameters at the first t-point t1 (as in results\\%s.txt):\n", nm);
                params_t1_out(ft, &P[d]);
                fprintf(ft, "\n");
                fprintf(ft, "Code2 writes ...LineInfo.dat, ...emiAbso.dat and EffSpIns.dat at tiInf = %s ps\n",
                        num(P[d].tiInf * 1e12));
                if (A.ok)
                    fprintf(ft, "(time step ti = %s ps with ti < tiInf <= ti+tstep); R and ni below are at this ti,\n"
                                "linear between t-points as in Code2.\n", num(A.ti * 1e12));
            }
            static const char *ZN[NZONE] = {"BS", "CORE", "CAP"};
            fprintf(ft, "\n%s plasma zones (BS: R1 >= %s um; CORE, CAP: ne >= %s e/cc):\n",
                    shortv ? "Only ACTIVE" : "All", num(S.min_R1), num(S.min_ne));
            for (int z = 0; z < NZONE; z++)
                fprintf(ft, "  %-5s %-10s %s\n", ZN[z], A.active[z] ? "active" : "not active", A.why[z]);
            fprintf(ft, "\n");
            table_broadening(ft, rundir, &S, "1.", act);
            table_losses(ft, rundir, &A, eff, act);
            fprintf(ft, "3-4. Frames.dat: YieFr1 * %s, convolved -> results\\%s_Spektrum.dat\n\n", num(S.factor), nm);
            table_lsf(ft, &S, LR);
            table_experiment(ft, &S, XR, nx);
            table_opacity(ft, eff, &S, act);
            table_ions(ft, &P[d], &A, act);
            fclose(ft);
            fprintf(log, "Written: results\\%s_tables%s.txt\n", nm, shortv ? "_short" : "");
        }
        if (!A.ok) fprintf(log, "WARNING: zone volumes not available: %s\n", A.note);
        if (eff) free(effT.v);
        swprintf(tp, MAX_PATH * 2, L"%ls\\%ls_Spektrum.dat", resdir, dirs[d].name);
        char msg[120];
        wchar_t frp[MAX_PATH * 2];
        swprintf(frp, MAX_PATH * 2, L"%ls\\Frames.dat", rundir);
        if (write_spektrum(frp, tp, &S, msg, sizeof msg))
            fprintf(log, "Written: results\\%s_Spektrum.dat (%s)\n", nm, msg);
        else fprintf(log, "Spektrum.dat not written: %s\n", msg);
    }
    fclose(log);

    con("\nRuns with results: %d.  Written to %s\n", nres, utf8(resdir));
    if (own_console()) { con("Press Enter to close..."); getchar(); }
    return 0;
}
