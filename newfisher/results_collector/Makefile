# CollectResults, FitSpectrum: static Windows exe (WinLibs gcc).  Build: mingw32-make
CC      = gcc
CFLAGS  = -O2 -Wall -Wextra -municode
LDFLAGS = -static -s

all: CollectResults.exe FitSpectrum.exe

CollectResults.exe: collect_results.c
	$(CC) $(CFLAGS) -o $@ $< $(LDFLAGS)

FitSpectrum.exe: fit_spectrum.c
	$(CC) $(CFLAGS) -o $@ $< $(LDFLAGS)

clean:
	rm -f CollectResults.exe FitSpectrum.exe
