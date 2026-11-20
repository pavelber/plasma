

******************************************************************


      SUBROUTINE DIFGEAR(T,TEND,NDIM1,POP,TOLSI,FCT,
     *   NWORK,LIW,ISTATE,K)

******************************************************************
****    Call to NAG subroutine D02EAF
**** output: POP
******************************************************************

      IMPLICIT REAL*8 (A-H,O-Z)
      INCLUDE 'param.inc'

      EXTERNAL FCT,FCTSRC,PEDERV
      DIMENSION POP(NDIM1),IPAR(NDIM1)
      COMMON /SOURCE/ SRCAMP,TIMEND,ISOURC,ISRCLV
      COMMON /INTEGR/ AMAT(NDIM,NDIM)
      COMMON /SCALE/ DSCL,SCL      
      CHARACTER RELABS*1
      
      ALLOCATABLE IWORK(:),WORKEAF(:),ATMP(:,:)

      ALLOCATE (IWORK(LIW+1000),STAT=IFLAG)
        CALL CHALL('IWORK',IFLAG)
      ALLOCATE (WORKEAF(NWORK),STAT=IFLAG)
        CALL CHALL('WORKEAF',IFLAG)
      ALLOCATE (ATMP(NDIM1,NDIM1),STAT=IFLAG)
        CALL CHALL('ATMP',IFLAG)

      IPAR = 0

      DO K1 = 1, NDIM1
        DO K2 = 1, NDIM1
          ATMP(K1,K2) = AMAT(K1,K2)
        END DO
      END DO


      IWORK = 0

      IWORK(6)  = 10000
      ITOL      = 1

c      IF (K.EQ.1) THEN
        ATOL    = 1.0D-20 ! who cares about too small populations?...
c      ELSE
c        ATOL    = 0.D0
c      ENDIF

      IOPT      = 1
      MF        = 21
      ISTATE    = 1
      ITASK     = 1
      
      WORKEAF = 0.D0

c      print*,'------ ------',T,TEND

c     not overshooting TEND
c      ITASK      = 4
c      WORKEAF(1) = TEND*1.001D0

c     define the step size (1/10th of TEND-T)

       WORKEAF(5) = (TEND - T)/1.D6
c      print*,' ini step to use: ',WORKEAF(5)
c      WORKEAF(5) = 0.D0

      DT = TEND - T

      CALL DVODE(FCT,NDIM1,POP,T,TEND,ITOL,TOLSI,ATOL,ITASK,ISTATE,
     *           IOPT,WORKEAF,NWORK,IWORK,LIW,PEDERV,MF,ATMP,IPAR)
     
      WRITE (*,'("  ####   Integration: ",1PE15.8,A,I4,A,1PE10.3,A,/)') 
     *  DT*DSCL,' s done by ',IWORK(11),
     *   ' steps of ',WORKEAF(11)*DSCL,' s'

      DEALLOCATE (WORKEAF,STAT=IFLAG)
        CALL CHDALL('WORKEAF',IFLAG)
      DEALLOCATE (IWORK,STAT=IFLAG)
        CALL CHDALL('IWORK',IFLAG)
      DEALLOCATE (ATMP,STAT=IFLAG)
        CALL CHDALL('ATMP',IFLAG)

      RETURN
      END
