include ../Make.conf

.SUFFIXES: .f .f90 

TOPDIR = ..

SRC = dqagi.f    dqagie.f   dqags.f    dqagse.f   dqelg.f    \
	dqk15i.f dqk21.f  dqng.f dqag.f dqage.f \
	dqage.f  dqk15.f  dqk21.f  dqk31.f  dqk41.f  dqk51.f dqk61.f
SRC90 = d1mach.f90  

#dqelg.f  dqk15i.f  dqpsrt.f

OBJS = ${SRC:.f=.o}
OBJS90 = ${SRC90:.f90=.o}

.f.o: 
	$(FC) -c ${FFLAGS} $<

.f90.o: 
	$(FC) -c ${FFLAGS} $<

qagi: ${OBJS} ${OBJS90} 
	ar r ${TOPDIR}/libnomad.a ${OBJS} ${OBJS90}

clean: 
	rm -f *.o *.a *~
