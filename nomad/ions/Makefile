include ../Make.conf

TOPDIR = ..

SRC =  ion_exc.f adaptsimpson.f

OBJS = ${SRC:.f=.o}

.c.o: 
	$(FC) -c ${FFLAGS} $<

ions: ${OBJS}
	ar r ${TOPDIR}/libnomad.a ${OBJS} 

clean: 
	rm -f *.o *.a *~
