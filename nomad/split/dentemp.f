

******************************************************************


      SUBROUTINE DENTEMP(POP,NDIM1,ADEN,CHDEN,EDEN,TEV,EDCN,T,
     *                   RADIUS,NEXCL,NDDEP,TEV2,PT2,K0)


**********************************************************
****    Here current Electron Density is calculated   ****
**** output parameters: EDEN, CHDEN, ZMEAN
**********************************************************


      IMPLICIT REAL*8 (A-H,O-Z)

      INCLUDE 'param.inc'

      DIMENSION POP(NDIM1)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS)
      COMMON /DMTRM/ NM1,NM2,NMT
      COMMON /ZMEAN/ ZMEAN,Z2MEAN,Z2ION,ELOSST,RLOSST,RRLOST
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      
      IF (NDIM.LT.NDIM1) STOP 'ERROR in DENTEMP: NDIM << NDIM1!'

      TOT    = 0.D0
      TOTCH  = 0.D0
      ZMEAN  = 0.D0
      Z2MEAN = 0.D0
      Z2ION  = 0.D0
      STDEV  = 0.D0
      SKEW   = 0.D0

      DO LY=1,NDIM1
        IF(NM1(LY).GT.1) TOTCH = TOTCH + POP(LY)
        ZMEAN = ZMEAN + (NM1(LY)-1)*POP(LY)
        Z2MEAN = Z2MEAN + (NM1(LY)-1)*(NM1(LY)-1)*POP(LY)
        TOT   = TOT   + POP(LY)
      ENDDO
      
      DO LY1 = 1,NDIM1
        STDEV = STDEV + (NM1(LY1) - 1 - ZMEAN)**2*POP(LY1)
        SKEW = SKEW + (NM1(LY1) - 1 - ZMEAN)**3*POP(LY1)
      ENDDO

      ADEN  = ADEN*TOT
      CHDEN = ADEN*TOTCH/TOT
      ZMEAN = ZMEAN/TOT
      Z2ION = Z2MEAN*ADEN/TOT
      STDEV = DSQRT(STDEV)/TOT
      SKEW  = SKEW/TOT
      
      EDEN = 0.D0

****  the following division by TOT is important for calculations
****  with source
      IF (NEXCL .EQ. 0) THEN
        DO K1=1,NDIM1
          EDEN = EDEN + ADEN*POP(K1)*(NM1(K1)-1)/TOT
        ENDDO
      ENDIF

      EDEN = EDEN + EDCN

**** multicomponent start

      IF (NDEBUG.EQ.3) THEN 
        OPEN (25,FILE='edcn.tmp')
        WRITE (25,*) EDEN
        CLOSE (25, STATUS='KEEP')

        CALL MYSTOP

        OPEN (25,FILE='mccrm.edn')
        READ (25,*) EDCN1
        CLOSE (25)

        EDEN = EDCN1

      ENDIF
**** multicomponent end     

      IF (NDDEP.EQ.3.OR.NDDEP.EQ.5) THEN
              IF (BP.NE.0.D0) THEN      
        EDEN = EDEN + DABS(BP)
        BP1  = DABS(BP)/EDEN
        ELSE IF (PT2.NE.0.D0) THEN
        EDEN = EDEN + DABS(PT2)
        PT2 = DABS(PT2)/EDEN
        ENDIF
        print*,'BP: ',BP
        print*,'New BP1: ',BP1
      ELSE
        BP1  = DABS(BP)
      ENDIF
      
      IF (EDEN .LE. 0.D0) THEN
        PRINT *,'EDEN = ',EDEN
        STOP 'ERROR in QUASI: Negative EDEN: '

      ENDIF

****   printout of either second Maxwellian or beam
      IF (PT2 .GT. 0.D0) THEN
        C2 = TEV2
        W2 = 0.D0
        P2 = PT2
      ELSE
        C2 = BC
        W2 = BFW
        P2 = BP1
      ENDIF

      PRINT     9754, T,TEV,ADEN,EDEN,RADIUS
      IF(K0.LT.0) RETURN
      WRITE (15,9755) 
     *  T,TEV,ADEN,EDEN,ZMEAN,STDEV,SKEW,RADIUS,RLOSST,ELOSST,RRLOST,C2,W2,P2
      WRITE (11,'(A)') '******************************************'
      WRITE (11,9754) T,TEV,ADEN,EDEN,RADIUS
 9754 FORMAT(/,' Time =',1PE14.7,':TeV =',0PF9.2,':IDen =',1PE12.5,
     *  ':EDen =',1PE20.13,':R =',0PF9.6,/)
 9755 FORMAT(1PE15.8,2X,0PF9.2,2(2X,1PE11.4),2X,0PF6.3,3X,0PF6.3,3X,0PF6.3,1X,
     *  7(3X, 1PE10.3))

      RETURN
      END
