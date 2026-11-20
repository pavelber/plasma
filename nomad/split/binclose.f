
***********************************************************************

      SUBROUTINE BINCLOSE(N)
      INTEGER K,N
      LOGICAL FILEEX
      CHARACTER FILES*9
      DIMENSION FILES(3)

      FILES(1) = 'excit.bin'
      FILES(2) = 'bcfp.bin'
      FILES(3) = 'rrec.bin'
      
      DO K=1,3
        IF (N.NE.0.AND.K.NE.N) CYCLE ! skip
        INQUIRE (FILE=FILES(K),EXIST=FILEEX)
        IF (FILEEX) THEN
          OPEN (35,FILE=FILES(K))
          CLOSE(35,STATUS='DELETE')
        ENDIF
      ENDDO

      RETURN
      END SUBROUTINE BINCLOSE

***********************************************************************

      FUNCTION SVFI3B(U)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This function calculates sigma*v for ionization or
****    3-body recombination for consequent averaging over
****    electron energy distribution
**** input: U - energy
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)

      INCLUDE 'param.inc'

      INTEGER ZI
      CHARACTER QNMB*14,LO*1
      
      REAL*4 DEGN,CIBM,DEGN0,PION

      DIMENSION ENRG1(NIMIN:NIMAX,NTRMS)
      DIMENSION DEGN(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * ENRG(NIMIN:NIMAX,NTRMS)

      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /IX/ TC,TC32,IX
      COMMON /IONCOM/ CI3BI,CI3BR
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2
      COMMON /PI/ PION(NIMIN:NIMAX),QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG

      X = U/UIL + IX
c      SGM=6.51D-14/UIL/UIL/X*AA*DLOG(X)/(1.D0+BB/X/X+CC/X)
      TMP1 = DLOG(X)/X

      IF (AA.LT.0.D0) THEN
        Y = 1.D0 - 1.D0/X
        OM = -AA*DLOG(X)+BB*Y*Y+CC*Y/X+BS*Y/X/X
        SGM = 3.81D-16*OM/DEGN(ZI,IL)/UIL/X
      ELSE
        SGM = CI3BI*TMP1/(1.D0 + BB/X/X + CC/X) 
        IF (ZI .EQ. 1) GOTO 10

        SELECT CASE (IION)
        CASE (1)
         X0 = RY/UIL
         TMP2 = BS*KS*TMP1
         IF (BS .GT. 0.D0) THEN
           LO = QNMB(ZI,IL)(6:6)
         ELSE
           LO = QNMB(ZI,IL)(2:2)
         ENDIF

         SELECT CASE (LO)
           CASE ('s')
             SGM = X0**1.9529D0 * 1.7794D-16 * TMP2
           CASE ('p')
             SGM = X0**1.9090D0 * 2.1597D-16 * TMP2
           CASE ('d')
             SGM = X0**1.6681D0 * 1.2131D-16 * TMP2
         END SELECT

        CASE (2)
         SGM = 4.5D-14*BS*KS*TMP1/UIL/UIL

        END SELECT

      ENDIF

c      SGM=SGM*KS*BS
10    IF(SGM.GT.SMX) SGM = SMX
c      VEL=5.93D7*DSQRT(U)
c      EED=1.9028317D-8*VEL
c      EED=EED*DEXP(-U/TC)/TC32
c     IF(U/TC.GT.650) THEN
c       EEXE = 0.D0
c     ELSE
      EEXE = DEXP(-U/TC)
c     ENDIF
      SVFI3B = SGM*U*EEXE*COMCOE

      IF (IBP.EQ.1) THEN 
        SVFI3B = SGM*5.93D7*DSQRT(U)*BHT
      ELSEIF (IBP.EQ.2) THEN
        SVFI3B = SGM*5.93D7*DSQRT(U)*DEXP(-(U-BC)**2*COMCOG1)*COMCOG2
      ENDIF

      IF (IX.EQ.0.AND.U.LT.UIL) SVFI3B = 0.D0

      IF(SVFI3B.LT.0.D0) THEN
       IF (NDEBUG.GE.0) THEN
        PRINT  '(''SVFI3B IS NEGATIVE for '',3i6)', zi, il, iu
        PRINT '(''   X ='',5E12.4,I3)',X,AA,BB,CC,SGM,IX
        CALL BINCLOSE(2)
        STOP 'ERROR in SVFI3B'
       ELSE IF (NDEBUG.EQ.-1) THEN
        PRINT  '(''SVFI3B IS NEGATIVE for '',3i6)', zi, il, iu
        PRINT '(''AA BB CC BS:'',3E11.4)',AA,BB,CC,BS
       ELSE
        SVFI3B = 0.D0
       ENDIF 
      ENDIF 

      IF(IX.EQ.0) RETURN
      COEF = CI3BR*X/(U + 1.D-7)
      SVFI3B = SVFI3B*COEF

      RETURN
      END
