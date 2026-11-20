include ../Make.conf

TOPDIR = ..

SRC = dgesv.f  dgetf2.f  dgetrf.f  dgetrs.f  dlaswp.f  lsame.f  xerbla.f  xerror.f \
      dtrsm.f  ilaenv.f  ieeeck.f  dgemm.f   dlamch.f  dswap.f  dger.f



OBJS = ${SRC:.f=.o}

.c.o: 
	$(FC) -c ${FA_FFLAGS} $<

qagi: ${OBJS}
	ar r ${TOPDIR}/xerror.a ${OBJS} 

clean: 
	rm -f *.o *.a *~
