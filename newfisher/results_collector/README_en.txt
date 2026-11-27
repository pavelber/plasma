CollectResults - collects the results of several Code2 runs
===========================================================

What it does
------------
CollectResults.exe looks at the subfolders of the folder it lies in. Each
subfolder is expected to be one Code2 (Co2feb26) run. The program creates a
folder "results" next to the exe and writes into it:

  results\log.txt
      Which subfolders were found and what each one is (see the table below),
      the main element, the stop time, the line-broadening input (TD or u3D),
      and for every run with results its full plasma parameters (all 10
      t-points, time settings, notes).

  results\<subfolder name>.txt   (one file for each run with results)
      A file meant to be read by a program:
        line 1        Code2 run: <subfolder name>
        lines 2-26    "label  value": the parameters at the first t-point t1:
                      Nbs, R1, R2, R3, ni (4 elements x 3 zones), Te=Ti
                      (3 zones), TD [eV] or u3D [cm/s] (3 zones), e-beam part
                      (3 zones). If the e-beam is not zero, 6 more lines
                      (centre, width). The value is the last field of the line.
        empty line
        the "hvKeV YieFr1" header and the first two columns of Frames.dat,
        exactly as they are in Frames.dat.

  results\<subfolder name>_tables.txt
      Tables for reading by people:
        1. BROADENING  from CorLineInfo.dat, BSsLineInfo.dat, CapLineInfo.dat:
                       Gauss, Lorentz, Voigt, PopUpper, flu (and SpS, Lambda,
                       Upper -> Lower) for the hvCeV [eV] given in settings.txt.
                       The energy must be exactly as in the file, else "not found".
        2. LOSSES      4pi * integral over all hv of emisFB, emisBB, emisFF,
                       emiTot [W/cc/sr/eV] from BSemiAbso.dat, CAPemiAbso.dat,
                       COREemiAbso.dat, times the zone volume -> W. Rows BS, CAP,
                       CORE, TOTAL; below them the same per cm3.
        5. OPACITY     abRbs, abRcore, abR3mR2 from EffSpIns.dat for the hvKeV
                       [keV] given in settings.txt (exactly as in the file).
        6. IONS        number of ions of element #1 = ni * zone volume;
                       V(BS) = sphere R1 (not times Nbs), V(CORE) = sphere R2,
                       V(CAP) = sphere R3 - sphere R2.
      R and ni are taken at the time step when Code2 prints these files
      (ti < tiInf <= ti+tstep), linear between t-points as in Code2.

  results\<subfolder name>_Spektrum.dat
      YieFr1 of Frames.dat times frames_factor, convolved section by section
      with the functions from settings.txt. Columns hvKeV, Spektrum.

settings.txt (next to the exe; a commented template is written if missing)
  line_energies_eV     = 13031.189 13084.100
  opacity_energies_keV = 13.20104
  frames_factor        = 2
  section = 12700 14000 gauss 20          FWHM [eV]
  section = 14000 20000 lorentz 10        FWHM [eV]
  section = 20000 26000 box 50            full width [eV]
  section = 26000 35000 formula 200 exp(-abs(x)/30)   f(x), x = E' - E [eV], on [-200, 200]
  Limits and widths in eV. A spectrum point E uses the function of the section
  it is in (Emin <= E < Emax); points outside all sections are not changed.
  Every function is normalized to 1 over its window, so the integral of the
  spectrum is kept; at the ends of Frames.dat only the part of the window
  inside the data is used. Functions allowed in a formula: exp sqrt abs sin
  cos tan atan log log10; also pi, e, + - * / ^ and brackets.

Subfolder status
  results (Frames.dat)          Frames.dat with data: a .txt is written
  Frames.dat empty              Code2 creates Frames.dat at the start and
                                fills it only at the end, so the run is still
                                going or was stopped. No .txt.
  inputs only, no Frames.dat    Params2.inp is there, the run was not started
  not a Code2 run               neither Params2.inp nor Frames.dat

How to run
----------
1. Put CollectResults.exe into the folder that holds the Code2 run folders:

     MyRuns\
       CollectResults.exe
       Kr_Te3000\    (Params*.inp, Frames.dat, ...)
       Kr_TD20000\
       ...

2. Double-click CollectResults.exe in Windows Explorer. No arguments needed.
   A console window lists what was found; press Enter to close it.
3. Open MyRuns\results\.

Running it again overwrites log.txt and the .txt files of the runs it finds.

Notes
-----
- Params2.inp is read the way Code2 reads it: by the order of the lines that
  start with a number, so extra or missing comment lines do not matter.
  Both Params2.inp forms work: Doppler temperature TD [eV] (Co2feb26) and
  "u3D" [cm/s] (older Code2); the kind is taken from the comment of the line.
- Element names come from the comments of the ni lines ("ni [i/cc] of Kr in
  BS"), ion masses from Params1.inp.
- Folder names may contain any letters (e.g. Russian).
- Windows 10 or 11 (64-bit). Nothing to install: the exe is statically linked.
