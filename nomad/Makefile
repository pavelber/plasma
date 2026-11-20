include ./Make.conf

SRC = codan.f
CODA = coda
LIB = libnomad.a xerror.a

SRCM = mcodan.f
CODAM = mcoda
LIBM = libnomad.a xerror.a libscalapack.a

OBJS = ${SRC:.f=.o}
OBJC = ${SRC:.c=.o}

OBJSM = ${SRCM:.f=.o}
OBJCM = ${SRCM:.c=.o}

all : stop lib coda
allm : stop lib codam
#all : lib coda
#allm : lib codam

par : ob coda

# Static executable (no dependency on the target machine's libgfortran/glibc):
#   make static
static : stop lib
	rm -f coda coda.exe
	$(MAKE) coda LDFLAGS="$(LDFLAGS) -static"

stop :	
	${CC} -c stop.c

lib : 
	@set -e; for i in $(SUBDIRS); do (cd $$i; $(MAKE)) || exit 1; done

coda : ${OBJS} ${OBJC}
#	${FC} -o $@ ${OBJS} ${LIB} ${LDFLAGS}
	${FC} -o $@ ${OBJS} stop.o ${LIB} ${LDFLAGS}

codam : ${OBJSM} ${OBJCM}
#	${FCM} -o $@ ${OBJSM} ${LIBM} ${LDFLAGSM}
	${FCM} -o $@ ${OBJSM} stop.o ${LIBM} ${LDFLAGSM}

clean : 
	@set -e; for i in $(SUBDIRS); do (cd $$i; $(MAKE) clean) || exit 1; done
	rm -f coda coda.exe *.o libnomad.a xerror.a

ob :
	rm -f codan.o
