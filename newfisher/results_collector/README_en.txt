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
