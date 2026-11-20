
***********************************************************************
      FUNCTION SVFHX(U)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This function calculates sigma*v for excitation or
****    deexcitation by heavy particles for consequent averaging over
****    electron energy distribution
**** input: U - energy
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

***********************************************************************

      IMPLICIT REAL*8(A-H,O-Z)
      INTEGER ZI,IX,ZPROJ
      EXTERNAL HEXCS

      CHARACTER QNMB*14

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0,PION

      DIMENSION DEGN(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * ENRG(NIMIN:NIMAX,NTRMS)
      DIMENSION ENRG1(NIMIN:NIMAX,NTRMS),NI(NIMIN:NIMAX,NTRMS),
     * NTRM(NIMIN:NIMAX),NTRM0(NIMIN:NIMAX),
     * NATRM(NIMIN:NIMAX),NTOTRM(NIMIN:NIMAX)

      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /IX/ TC,TC32,IX
      COMMON /EXCF/ A,B,C,D,E,F,NXN
      COMMON /PI/ PION(NIMIN:NIMAX),QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /EXCOM/ CEXREG
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /HEXC/ EHEAVY,COMCHX,HMASS,ZPROJ,IHEXC,LOPTU,LOPTL


      X    = U/DELE
      X1   = X + IX
      X12  = X1*X1
      X1I  = 1.D0/X1
      X12I = 1.D0/X12

      SGM = HEXCS(NI(ZI,IU),LOPTU,NI(ZI,IL),LOPTL,
     *            HMASS,X1*DELE,ZPROJ,ZI-1,-CIC,DELE)

      IF (SGM .GT. SMX) SGM = SMX
      IF (IX.EQ.0.AND.U.LT.DELE) SGM = 0.D0

c      if(zi.eq.16.and.il.eq.1.and.iu.eq.15.and.ix.eq.0) print*,x,sgm

      SVFHX = SGM * U *  DEXP(-U/TC) * COMCHX * X1/X
      IF(IX.EQ.1) SVFHX = SVFHX * DEGN(ZI,IL)/DEGN(ZI,IU)

      IF(SVFHX.LT.0.D0) THEN
       IF (NDEBUG.GE.0) THEN
        PRINT  '(''SVFHX is NEGATIVE for '',3i6,'': X1= '',1pe10.3,
     *  /,''Sigma= '',1pe11.3,'' SVFHX= '',1pe11.3,/,5(1pe11.3,1x)
     *  )',
     *  zi, il, iu, x1, sgm, svfhx
        CALL BINCLOSE(1)
        STOP 'ERROR in SVFHX'
       ELSE IF (NDEBUG.EQ.-1) THEN
        PRINT  '(''SVFHX is NEGATIVE for '',3i6,'': X1= '',1pe10.3
     *   )', zi, il, iu, x1
       ELSE
        SVFHX = 0.D0
       ENDIF
      ENDIF 

      RETURN
      END
