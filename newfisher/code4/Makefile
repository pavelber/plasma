# Code4 (2-zone cylindrical plasma of stainless steel), GNU Fortran + OpenMP, no NAG
#
# Windows (WinLibs / MinGW-w64):   mingw32-make
# Linux:                           make
#
#   all (default)  - build $(EXE)
#   debug          - build $(DBG): bounds checking, backtrace, traps (very slow)
#   test           - 4 time steps of two cases against the original Code4.exe, ~1 min (needs python)
#   test-full      - the full delivered run against orig/*.dat, several min
#   run            - full run with the inputs of orig/ in the folder run/
#   clean          - remove build/ and the executables
#
# ARCH: instruction set. The default x86-64-v3 (AVX2) runs on any PC since ~2015;
# for an older one:  make ARCH=x86-64

FC := gfortran
ifeq ($(OS),Windows_NT)
  EXE      := Code4_gnu.exe
  DBG      := Code4_dbg.exe
  LDSTATIC := -static
  PYTHON   ?= python
else
  EXE      := Code4_gnu
  DBG      := Code4_dbg
  LDSTATIC :=
  PYTHON   ?= python3
endif

ARCH   ?= x86-64-v3
OPT    ?= -O3 -march=$(ARCH)
# -std=legacy: old extensions of the original source (PAUSE, mixed-type arguments)
COMMON := -std=legacy -ffree-line-length-none -fopenmp
B      := build
BD     := build_dbg

MODS   := mo1co4 co4_util co4_numerics co4_atomic
OTHER  := lzfix code4_procs code4_rad code4_main
OBJS   := $(addprefix $(B)/,$(addsuffix .o,$(MODS) $(OTHER)))
DOBJS  := $(addprefix $(BD)/,$(addsuffix .o,$(MODS) $(OTHER)))

.PHONY: all debug run test test-full clean

all: $(EXE)

$(EXE): $(OBJS)
	$(FC) $(OPT) $(COMMON) $(LDSTATIC) $(OBJS) -o $@

$(B)/%.o: src/%.f90 | $(B)
	$(FC) $(OPT) $(COMMON) -J$(B) -c $< -o $@

debug: $(DBG)

$(DBG): $(DOBJS)
	$(FC) -g $(COMMON) $(LDSTATIC) $(DOBJS) -o $@

$(BD)/%.o: src/%.f90 | $(BD)
	$(FC) -g -O1 -fcheck=all,no-array-temps -fbacktrace -ffpe-trap=invalid,zero $(COMMON) -J$(BD) -c $< -o $@

$(B) $(BD):
	mkdir $@

# order of the modules
DEPS = $(1)/co4_numerics.o $(1)/co4_util.o $(1)/lzfix.o: $(1)/mo1co4.o
$(call DEPS,$(B))
$(call DEPS,$(BD))
$(B)/co4_atomic.o: $(B)/mo1co4.o $(B)/co4_numerics.o
$(BD)/co4_atomic.o: $(BD)/mo1co4.o $(BD)/co4_numerics.o
$(B)/code4_procs.o $(B)/code4_rad.o $(B)/code4_main.o: $(addprefix $(B)/,$(addsuffix .o,$(MODS)))
$(BD)/code4_procs.o $(BD)/code4_rad.o $(BD)/code4_main.o: $(addprefix $(BD)/,$(addsuffix .o,$(MODS)))

test: $(EXE)
	$(PYTHON) tests/run_tests.py quick

test-full: $(EXE)
	$(PYTHON) tests/run_tests.py full

run: $(EXE)
	$(PYTHON) tests/run_tests.py run

clean:
	$(PYTHON) -c "import shutil,os; [shutil.rmtree(d,1) for d in ('$(B)','$(BD)','tests/_work')]; [os.remove(f) for f in ('$(EXE)','$(DBG)') if os.path.exists(f)]"
