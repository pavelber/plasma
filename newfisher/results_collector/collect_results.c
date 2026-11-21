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

/* Writes the first two columns of Frames.dat, keeping their alignment.
   Returns the number of data lines (header excluded), -1 if not readable. */
static int frames_out(FILE *f, const wchar_t *path, int *nonzero)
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
        if (f) fprintf(f, "%.*s\n", (int)(p - s), s);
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

    /* list subfolders */
    static Dir dirs[4096];
    int nd = 0;
    WIN32_FIND_DATAW fd;
    swprintf(path, MAX_PATH * 2, L"%ls\\*", base);
    HANDLE h = FindFirstFileW(path, &fd);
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

    SYSTEMTIME now; GetLocalTime(&now);
    fprintf(log, "CollectResults: Code2 results in %s\n", utf8(base));
    fprintf(log, "Date: %04d-%02d-%02d %02d:%02d\n", now.wYear, now.wMonth, now.wDay, now.wHour, now.wMinute);
    fprintf(log, "Subfolders found: %d\n\n", nd);
    con("Folder: %s\nSubfolders: %d\n\n", utf8(base), nd);

    /* pass 1: short table; pass 2: details */
    static int status[4096];      /* 0 no Code2 files, 1 inputs only, 2 results */
    static Params P[4096];
    static int frames_n[4096], frames_nz[4096];
    static FILETIME frames_t[4096];
    int nres = 0;

    for (int d = 0; d < nd; d++) {
        wchar_t fr[MAX_PATH * 2], p2[MAX_PATH * 2], p1[MAX_PATH * 2];
        swprintf(fr, MAX_PATH * 2, L"%ls\\%ls\\Frames.dat", base, dirs[d].name);
        swprintf(p2, MAX_PATH * 2, L"%ls\\%ls\\Params2.inp", base, dirs[d].name);
        swprintf(p1, MAX_PATH * 2, L"%ls\\%ls\\Params1.inp", base, dirs[d].name);
        int has_fr = file_exists(fr, &frames_t[d], NULL);
        int has_p2 = file_exists(p2, NULL, NULL);
        memset(&P[d], 0, sizeof P[d]);
        if (has_p2) { read_params2(p2, &P[d]); read_params1(p1, &P[d]); }
        status[d] = has_fr ? 2 : has_p2 ? 1 : 0;
        if (has_fr) {
            frames_n[d] = frames_out(NULL, fr, &frames_nz[d]);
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
        const char *nm = utf8(dirs[d].name);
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
            swprintf(fr, MAX_PATH * 2, L"%ls\\%ls\\Frames.dat", base, dirs[d].name);
            frames_out(f, fr, &nz);
            fclose(f);
        }
    }
    fclose(log);

    con("\nRuns with results: %d.  Written to %s\n", nres, utf8(resdir));
    if (own_console()) { con("Press Enter to close..."); getchar(); }
    return 0;
}
