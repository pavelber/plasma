
************************************************************************

      FUNCTION DICAPT(ZI,IU,IL,BSMP1)

******************************************************************
****  Rate of dielectronic capture with account of T2 or beam **** 
****
****  NOT A REAL INTEGRATION!!!  
******************************************************************

      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER ZI
      REAL*4 BSMP1

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0,PION

      CHARACTER QNMB*14
      DIMENSION A1(NIMIN:NIMAX),B1(NIMIN:NIMAX),C1(NIMIN:NIMAX),
     * KSI(NIMIN:NIMAX,NTRMS)
     * ,KSIN(NIMIN:NIMAX,NTRMS)
c     * ,BSMP(NIMIN:NIMAX,NTRMS,NTRMS,4)
      DIMENSION ENRG(NIMIN:NIMAX,NTRMS),DEGN(NIMIN:NIMAX,NTRMS),
     * CIBM(NIMIN:NIMAX,NTRMS)
     * ,ENRG1(NIMIN:NIMAX,NTRMS)
      COMMON /IONIZ/ A1,B1,C1,KSI,KSIN
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     *              ,TEV232,RADIUS
      COMMON /BEAM/ BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2
      COMMON /PI/ PION(NIMIN:NIMAX),QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG

      HBAR2P = 4.13567D-15
c      U = ENRG(ZI,IL) - (ENRG1(ZI,1)+ENRG(ZI+1,IU)) !<--- free electron energy

      U = ENRG(ZI,IL) - (PION(ZI)+ENRG(ZI+1,IU)) !<--- free electron energy, IP lowering ignored for AI

      

      IF (U.LT.0.D0) THEN 
        IF (NDEBUG.NE.0) THEN
          WRITE(12,'(A,I3,I7,I7,2x,1pE12.5)') '-- Negative energy for DICAPT: Z IL IU',ZI,IL,IU,U
          WRITE(12,'(F12.3,2X,F12.3,2X,F12.3)') ENRG(ZI,IL),PION(ZI),ENRG(ZI+1,IU)
        ENDIF
        U = 1.0D0 ! U cancels out in the final product AA*EED*VEL for Maxwellian (not for beam)
c        DEGN(ZI,IL) = 1d-20
      ENDIF

      AA = HBAR2P*DEGN(ZI,IL)/DEGN(ZI+1,IU)*8.79D-17/2.D0*13.6057/U*BSMP1

      VEL = 5.93D7*DSQRT(U)
      EED = 1.9028317D-8*VEL*DEXP(-U/TEV)/TEV32
      IF (PT2.GT.1.D-10) 
     *  EED = (1-PT2)*EED+PT2*1.9028317D-8*VEL*DEXP(-U/TEV2)/TEV232
      IF (BP1.GT.1.D-10) THEN
        EED = (1.D0-BP1)*EED
        IF (BP.GT.1.D-20) THEN
          IF (U.GE.BLOW.AND.U.LE.BUPP) EED = EED+BP1*BHT
        ELSEIF (BP.LT.-1.D-20) THEN
          EED = EED+BP1*DEXP(-(U-BC)**2*COMCOG1)*COMCOG2
        ENDIF
      ENDIF
      
      DICAPT = AA*EED*VEL

      RETURN

      END
