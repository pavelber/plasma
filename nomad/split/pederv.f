
************************************************************************

      SUBROUTINE PEDERV (NDIM1,T,POP,ML,MU,PD,NROWPD,ATMP,IPAR)

****   calcuates Jacobian for time integration

      IMPLICIT REAL*8 (A-H,O-Z)

      INCLUDE 'param.inc'

c      COMMON /DMNSN/NDIM1
      DIMENSION POP(NDIM1),PD(NDIM1,NDIM1),ATMP(NDIM1,NDIM1),IPAR(NDIM1)
      COMMON /SCALE/ DSCL,SCL
c      COMMON /INTEGR/ AMAT(NDIM,NDIM)


      DO I = 1,NDIM1
        DO J = 1,NDIM1
          PD(I,J) = ATMP(I,J)*DSCL
        END DO
      END DO

      RETURN
      END
