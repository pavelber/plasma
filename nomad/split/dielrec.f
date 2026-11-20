
*************************************************************

      FUNCTION DIELREC(T0,NDIREC)

cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Calculates rates of dielectronic recombination for        ****
****    Maxwellian distribution only                              ****
**** input: T0 - temperature
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)
      INTEGER ZI,ZI1,ZP,ZPP,Z

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0

      DIMENSION DEGN(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * UB(NIMIN:NIMAX,NTRMS)
      DIMENSION ENRG1(NIMIN:NIMAX,NTRMS)
      DIMENSION NI(NIMIN:NIMAX,NTRMS),NTRM(NIMIN:NIMAX),
     * NTRM0(NIMIN:NIMAX),NATRM(NIMIN:NIMAX),
     * NTOTRM(NIMIN:NIMAX)
      COMMON/R/ ENRG1,UB,DEGN,CIBM
      COMMON/PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /CI/ DELE,CIC,IL,IU
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /MAZZ/ DMAZZ(2:NIMAX,8),GUFAC(NIMIN:NIMAX,0:1,16)

********************************************************
**** Here dielectronic recombination goes only from ****
**** ground state to aggregate OR highest level     ****
********************************************************
      NDIR1=0

      IF (NDIREC.GE.10) THEN
        NDIREC=NDIREC-10
        NDIR1=1
      ENDIF

      ZI1 = ZI + 1
      DIELREC = 0.D0
      NEL = NUCCH - ZI
      IF (ZI.EQ.NUCCH) STOP 
     *  'ERROR in DIELREC: There is NO Diel.Rec. for Z=NUCCH'

      SELECT CASE (NDIREC)

       CASE(1)
**** Burgess-Merts-Cowan-Magee formula ****


      DO K=1,NTRM(ZI1)-1
        IF(CIBM(ZI1,K).GT.-1.D-6)
     *    CYCLE
        HI=(ENRG1(ZI1,1)-ENRG1(ZI1,K))/RY/ZI1/ZI1
        HI1=ZI*ZI*ZI*0.015D0/ZI1/ZI1+1.D0
        HID=HI/HI1
        BETA=ZI1*ZI1*RY/T0
        IF(NI(ZI1,1).EQ.NI(ZI1,K)) THEN
          AD=1.D0/(1.d0+.105d0*ZI1*HI+0.015*ZI1*ZI1*HI*HI) !<--- Burgess
        ELSE
          AD=.5D0/(1.D0+.21D0*ZI1*HI+0.03D0*ZI1*ZI1*HI*HI) !<--- Merts
        ENDIF
        AD=4.8D-11*ABS(CIBM(ZI1,K))*AD
        BD=DSQRT(ZI*HI/(ZI*ZI+13.4D0))*AD
        HIDA=BD*BETA**1.5d0*DEXP(-BETA*HID)
        DIELREC=DIELREC+HIDA*EDEN
      ENDDO

      CASE (2)

*******************************************************
****    Here: Hahn, JQSRT, v.49, No.1, p.81 (1993) ****
*******************************************************

      T=T0/1000  ! <----- In this paper Temp is in keV !!! 

****    alfa(1s)   ****

      A1 = 1230.D0*DEXP(-44.D0/(NUCCH+2.86))/NUCCH**0.14D0
      A2 = 0.0075*(NUCCH+1.D0/NEL)**2
      A3 = 0.0222D0*NUCCH
      RATE1s = A1*DEXP(-A2/T)/T**1.5*DEXP(-A3*(NEL-2)*(NEL-2))
      RATE1s = RATE1s*(6.D0/(4.D0+NEL))**0.9D0*1.D-13
      DIELREC = DIELREC + RATE1s*EDEN
      IF (NDIR1.EQ.1) WRITE (29,'(A,1PE10.3,A,I3,A,F7.3)') 
     *  'Rate1s=',rate1s,' ZI=',ZI,' TkeV=',T
      IF(NEL.LE.2) RETURN

****    alfa(2s)   ****

      Z = NUCCH-2
      IF (NEL.GE.10) GOTO 30
      B1 = 52.D0*(NUCCH/(10+0.011*NUCCH*NUCCH))**.65D0
      B1 = B1*DEXP(-18.D0/(1+Z))
      B2 = 0.0023*Z/(1.D0+0.0015*Z*Z)
      B3 = 0.8D0
      RATE2s = B1*DEXP(-B2/T)/T**1.5*(NEL-2)*(10-NEL)*(NEL+B3)**(-2.5)
      RATE2s = RATE2s*(1.D0+0.3D0/T**0.21)*1d-13
      DIELREC = DIELREC+RATE2s*EDEN
      IF (NDIR1.EQ.1) write(29,*) 'Rate2s=',rate2s,' ZI=',ZI,' TkeV=',T

****    alfa(2p)   ****

30    C1 = 2.15*DEXP(-0.004D0*(Z-35)*(Z-35))*Z**1.8
      C2 = 0.00115*Z*Z*(1.D0-0.003D0*Z)
      C3 = 0.17
      Fc = DEXP(-C3*DABS(NEL-9.6D0))*DSQRT(10.D0/(NEL+1))
      RATE2p = Fc*C1*DEXP(-C2*(1.D0+0.0001/(NEL+1))/T)/T**1.5D0*1d-13
      DIELREC = DIELREC+RATE2p*EDEN
      IF (NDIR1.EQ.1) write(29,*) 'Rate2p=',rate2p,' ZI=',ZI,' TkeV=',T
      IF(NEL.LE.10) RETURN

****    alfa(3s)   ****

      ZP = NUCCH-10
      D1 = 0.16D0*ZP*ZP*DEXP(-0.11D0*ZP)
      D2 = 0.0024D0*ZP*(1.D0-0.01D0*ZP)
      D3 = 6.D0
      RATE3s = D1*DEXP(-D2/T*(1.-0.15*(NEL-10)**(-1.5)))/T**1.5*1d-13
      RATE3s = RATE3s*(NEL-10)*(NUCCH-NEL)/(NEL-D3)
      DIELREC = DIELREC+RATE3s*EDEN
      IF (NDIR1.EQ.1) write(29,*) 'Rate3s=',rate3s,' ZI=',ZI,' TkeV=',T

****    alfa(3p)   ****

      ZP = NUCCH-10
      ZPP = NUCCH-7
      E1 = 0.45*DEXP(ZP/(4.+0.02D0*ZP))/ZP
      E2 = 0.0003*ZPP*ZPP*(1.-0.003*ZPP)
      E3 = 0.02
      RATE3p = E1*DEXP(-E2/T)/T**1.5*DEXP(-E3*(NEL-12)**2)
      RATE3p = RATE3p*(NEL-10)*(NUCCH-10)/8.D0*1D-13
      DIELREC = DIELREC+RATE3p*EDEN
      IF (NDIR1.EQ.1) write(29,*) 'Rate3p=',rate3p,' ZI=',ZI,' TkeV=',T

      IF(NEL.LE.13) THEN
        RETURN
      ELSE
        STOP 'ERROR in DIELREC: Number of electrons > 13 !!!'
      ENDIF

      CASE (3)
**** P. Mazzotta et al, A&ASS, 133, 403 (1998)
       DO K = 1,4
         DIELREC = DIELREC + DMAZZ(ZI1,K)*DEXP(-DMAZZ(ZI1,K+4)/T0)
       END DO
       DIELREC = DIELREC/T0**1.5D+00*EDEN

      CASE (4)
**** M.F. Gu, ApJ, 590, 1131 (2003)
       DO KDN = 0,1
         DO K = 1,8
           DIELREC = DIELREC + 
     *       GUFAC(ZI1,KDN,K+8)*GUFAC(ZI1,KDN,K)**1.5D0*
     *       DEXP(-GUFAC(ZI1,KDN,K)/T0)
         END DO
       END DO
       DIELREC = 1D-10*DIELREC/T0**1.5D+00*EDEN ! 1e-10 is Gu's coeff

      END SELECT



      RETURN
      END
