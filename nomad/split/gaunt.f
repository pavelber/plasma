
***********************************************************************

      FUNCTION GAUNT(X)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This function calculates the Gaunt factor for
****    the Van Regemorter formula
**** input: X - ratio E/deltaE
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)
      INTEGER ZI

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0

      DIMENSION DEGN(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * ENRG(NIMIN:NIMAX,NTRMS)
      DIMENSION ENRG1(NIMIN:NIMAX,NTRMS),NI(NIMIN:NIMAX,NTRMS),
     * NTRM(NIMIN:NIMAX),NTRM0(NIMIN:NIMAX),
     * NATRM(NIMIN:NIMAX),NTOTRM(NIMIN:NIMAX)
      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /CI/ DELE,CIC,IL,IU
      COMMON /EXCF/ A,B,C,D,E,F,NXN

      IF (NXN.EQ.-1) GOTO 10
      GAUNT = 0.1D0/X/X
      IF (F.GT.1D50) RETURN  !<--- F>1D50 : spin-forbidden van-Regemorter
      GAUNT = 0.2D0
      IF (CIC.GT.1D-10) RETURN
10    GAUNT = 0.276D0 * DLOG(X)
      IF (ZI.EQ.1) RETURN

      IF (NI(ZI,IL).NE.NI(ZI,IU)) THEN
        GAUNT = 0.16D0
        IF (X.GT.1.7855208D0) GAUNT = 0.276D0*DLOG(X)
        IF (ZI.EQ.NUCCH) GAUNT = 0.349D0*DLOG(X) + 0.0988D0 + 0.455D0/X
      ELSE IF (ZI.GT.2) THEN
        Q = (1.D0-1.D0/ZI)*(.7D0+1.D0/NI(ZI,IL))
        GAUNT = 0.6D0*Q + 0.276D0*DLOG(X)
      ELSE
        GAUNT = 0.31D0
        IF (X.GT.3.0746418D0) GAUNT = 0.276D0*DLOG(X)
      ENDIF

      RETURN
      END
