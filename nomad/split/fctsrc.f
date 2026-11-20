
************************************************************************

      SUBROUTINE FCTSRC (YY,POP,DERY)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This subroutine calculates r.h.s. of the basic system of
****    differential equations dN/dt=A*N
****    with source function for some level
**** called from DIFGEAR
**** output: DERY
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)

      INCLUDE 'param.inc'

      DIMENSION POP(NDIM),DERY(NDIM)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS)
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /DMNSN/NDIM1
      COMMON /SCALE/ DSCL,SCL /SOURCE/ SRCAMP,TIMEND,ISOURC,ISRCLV
      COMMON /INTEGR/ AMAT(NDIM,NDIM)

      DO i=1,NDIM1
        DERY(i)=0.D0
      END DO

      IF (ISOURC.EQ.1) THEN                   ! Linear amount
        DERY(NMT(ISRCLV,1)) = SRCAMP
      ELSE IF (ISOURC.EQ.2) THEN              ! Parabolic amount
        DERY(NMT(ISRCLV,1)) = SRCAMP*YY*DSCL
      ELSE IF (ISOURC.EQ.3) THEN              ! Cubic amount
        DERY(NMT(ISRCLV,1)) = 4.D0*SRCAMP*YY/TIMEND*DSCL*
     *    (1.D0-YY*DSCL/TIMEND)
        IF (DERY(NMT(ISRCLV,1)).LT.0.D0) DERY(NMT(ISRCLV,1)) = 0.D0
      ELSE IF (ISOURC.EQ.4) THEN              ! Cubic amount
        DERY(NMT(ISRCLV,1)) = SRCAMP*YY*DSCL*YY*DSCL
      ENDIF

      DO i = 1,NDIM1
        DO j = 1,NDIM1
          DERY(i) = DERY(i) + AMAT(i,j)*POP(j)
        END DO
        DERY(i) = DERY(i)*DSCL
      END DO

      RETURN
      END
