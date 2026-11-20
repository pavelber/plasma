# CollectResults: static Windows exe (WinLibs gcc).  Build: mingw32-make
CC      = gcc
CFLAGS  = -O2 -Wall -Wextra -municode
LDFLAGS = -static -s

CollectResults.exe: collect_results.c
	$(CC) $(CFLAGS) -o $@ $< $(LDFLAGS)

clean:
	rm -f CollectResults.exe
