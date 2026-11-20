include ../Make.conf


TOPDIR = ..

SRC = dqagi.f  dqagie.f dqelg.f dqk15i.f dqpsrt.f 
#xerror.f
#dqelg.f  dqk15i.f  dqpsrt.f

OBJS = ${SRC:.f=.o}

.c.o: 
	$(FC) -c ${FFLAGS} $<

qagi: ${OBJS}
	ar r ${TOPDIR}/libqagi.a ${OBJS}

clean: 
	rm -f *.o *.a *~


