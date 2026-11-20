
************************************************************************

      SUBROUTINE FCT (NDIM1,T,POP,DERY,ATMP,IPAR)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This subroutine calculates r.h.s. of the basic system of
****    differential equations dN/dt=A*N
**** called from DIFGEAR
**** output: DERY
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)

      INCLUDE 'param.inc'

c      COMMON /DMNSN/NDIM1
      DIMENSION POP(NDIM1),DERY(NDIM1),ATMP(NDIM1,NDIM1),IPAR(NDIM1)
      COMMON /SCALE/ DSCL,SCL
c      COMMON /INTEGR/ AMAT(NDIM,NDIM)

      DO i=1,NDIM1
        DERY(i) = 0.D0
      END DO

      DO i = 1,NDIM1
        DO j = 1,NDIM1
          DERY(i) = DERY(i) + ATMP(i,j)*POP(j)
        END DO
        DERY(i) = DERY(i)*DSCL
      END DO

      RETURN
      END
