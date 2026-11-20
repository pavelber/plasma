
************************************************************************

      FUNCTION SVFRR(U)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This function calculates sigma*v for radiative
****    recombination for consequent averaging over
****    electron energy distribution
**** input: U - energy
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)
      INCLUDE 'param.inc'

      INTEGER ZI
      LOGICAL LRRRJ
      CHARACTER QNMB*14

      REAL*4 DEGN,CIBM,DEGN0,PION

      DIMENSION NTRM(NIMIN:NIMAX),NI(NIMIN:NIMAX,NTRMS),
     * NTRM0(NIMIN:NIMAX),NATRM(NIMIN:NIMAX)
     * ,NTOTRM(NIMIN:NIMAX)
      DIMENSION DEGN(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * ENRG(NIMIN:NIMAX,NTRMS),
     * ENRG1(NIMIN:NIMAX,NTRMS)

      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /RRCS/R(5),PH(6,0:5,5),NHYD,LHYD
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /LAGGR/ LAGGR(NIMIN:NIMAX),NCONTL
      COMMON /IX/TC,TC32,IX
      COMMON /PI/ PION(NIMIN:NIMAX),QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /RRNL/ RRNL(20,0:19,6),LRRRJ

            
c      ANI=NI(ZI,IL)+1-NI(ZI,1)     !<----- shifting principal quantum number
c      ANI2=ANI*ANI
c      AZI2=ZI*ZI
c      RAT=DEGN(ZI,IL)/ANI2/LAGGR(ZI)
c      SGMR=2.1D-22*RY*RY*AZI2*AZI2*RAT/U/(U+EI)/ANI2/ANI
      
c      do not worry about NXN

c       NXN = JNINT(R(1))
c       NN  = JNINT(R(3))
        NXN = R(1) + 0.1d0
        NN  = R(3) + 0.1d0

      SELECT CASE(NXN)
        CASE (-1)   ! Kramers from Sobelman Eq. (9.266)
c         SPIZ = 7.91D-18/ZI/ZI*((EI+U)/U)**3*NI(ZI,IL)
         SPIZ = 7.91D-18/ZI/ZI*(EI/(U+EI))**3*NI(ZI,IL)
c         print*,NI(ZI,IL),spiz

        CASE (1)   ! D.A.Verner et al, ApJ, 465, 487 (1996)
c         SPIZ = 1.D-18*R(3)
c         X    = (U + EI)/R(2) - R(7)
c         Y    = DSQRT(X*X + R(8)*R(8))
c         YYA  = DSQRT(Y/R(4))
c         Q    = 0.5*R(5) - 5.5 - R(9)
c         FY   = ((X - 1)*(X - 1) + R(6)*R(6))
c         FY   = FY*Y**Q/(1.D0 + YYA)**R(5)
c         SPIZ = SPIZ*FY

        CASE (2)   ! R.E.H.Clark et al, ADNDT, 1986
c         X    = (U + EI)/EI
c         CF1  = NUCCH + R(4) + R(5)/NUCCH
c         CF1  = CF1*CF1
c         CF2  = NUCCH + R(6) + R(7)/NUCCH
c         CF2  = CF2*CF2
c         SPIZ = 0.D0

c         DO K=1,NN
c           SPIZ = SPIZ + R(7+K)*X**(R(2) + K - 1)/CF1
c         ENDDO
c         DO K=NN+1,4
c           SPIZ = SPIZ + R(7+K)*X**(R(2) + K - 1)/CF2
c         ENDDO

        CASE (3)   !  [H] cross sections from D.Verner 
         X1 = (U + EI)/EI
         IF (NHYD.GE.7) THEN
           SPIZ = 7.9D-18*NHYD/X1**3/ZI/ZI
           GOTO 30
         ENDIF
         SPIZ = 0.D0
         DO LL = 0,NHYD-1
          IF (NHYD.EQ.2.AND.QNMB(ZI,IL)(6:6).EQ.'p'.AND.LL.NE.1) CYCLE
          IF (NHYD.EQ.2.AND.QNMB(ZI,IL)(6:6).EQ.'s'.AND.LL.NE.0) CYCLE
          X    = X1/PH(NHYD,LL,1)
          Q    = 3.5d0 + LL - .5D0*PH(NHYD,LL,2)
          SP   = PH(NHYD,LL,5)*(1.D0 + PH(NHYD,LL,3)/X)**PH(NHYD,LL,4)
          SP   = 8.797D-17*SP/X**Q/(1.D0 + SQRT(X))**PH(NHYD,LL,2)
          SPIZ = SPIZ + (2*LL + 1)*SP/NHYD/NHYD/NUCCH/NUCCH
         ENDDO

        CASE (4)                           ! (A+B/X+C/X/X)/X**(3.5+L)
         X = (U+EI)/EI
         SPIZ = (R(2) + R(3)/X + R(4)/X/X) * X**(-3.5-R(5)) !* BS

        CASE (5)   !  H-like nl from Rozsnyai & Jacobs, ApJ 327, 485 (1988)
         X = (U+EI)/EI
         SPIZ = COKRA * NHYD / ZI / ZI / X**3
         IF (X .LE. RRNL(NHYD,LHYD,6)) THEN
           SPIZ = SPIZ * X * RRNL(NHYD,LHYD,1) /
     *       (RRNL(NHYD,LHYD,3)+X)**RRNL(NHYD,LHYD,2)
         ELSE
           SPIZ = SPIZ * X * RRNL(NHYD,LHYD,4) /
     *       (RRNL(NHYD,LHYD,5)+X)**(LHYD+1.5D0)
         ENDIF

      END SELECT

      
30    IF (IX.EQ.-1) THEN
        SVFRR = SPIZ
        RETURN
      ENDIF

      SGMR = DEGN(ZI,IL)/DEGN(ZI+1,IU)*(U + EI)*(U + EI)/U/1.02D6*SPIZ
      IF(SGMR.GT.SMX) SGMR=SMX
      VEL = 5.93D7*DSQRT(U)

c no beam
      IF (IBP.EQ.0) THEN
        EED = 1.9028317D-8*VEL
        EED = EED*DEXP(-U/TC)/TC32
c rectangular beam
      ELSEIF (IBP.EQ.1) THEN 
        EED = BHT
c gaussian beam
      ELSEIF (IBP.EQ.2) THEN
        EED = DEXP(-(U-BC)**2*COMCOG1)*COMCOG2
      ENDIF

      SVFRR = SGMR*VEL*EED

      IF(SVFRR.LT.0.D0) THEN
       IF (NDEBUG.GE.0) THEN
        PRINT  '(''SVFRR is NEGATIVE for '',3i6,'' X='',1Pd12.5)',
     *    zi,iu,il,x
        CALL BINCLOSE(3)
        STOP 'ERROR in SVFRR'
       ELSE IF (NDEBUG.EQ.-1) THEN
         PRINT  '(''SVFRR is NEGATIVE for '',3i6,'' X='',1Pd10.3)',
     *    zi,iu,il,x
       ELSE
        SVFRR = 0.D0
       ENDIF
      ENDIF 

      RETURN
      END
