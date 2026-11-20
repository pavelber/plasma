include ../Make.conf


TOPDIR = ..

SRC =  dgefs.f dgeco.f dvode.f

OBJS = ${SRC:.f=.o}

.f.o: 
	$(FC) -c $(FA_FLAGS) $<

qagi: ${OBJS}
	ar r ${TOPDIR}/libnomad.a ${OBJS} 

clean: 
	rm -f *.o *.a *~
