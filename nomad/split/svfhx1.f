
***********************************************************************

      FUNCTION SVFHX1(U)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Just for Sasha Marchuk

**** input: U - energy
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

***********************************************************************

      IMPLICIT REAL*8(A-H,O-Z)
      INTEGER ZI,IX,ZPROJ
      EXTERNAL HEXCS

      INCLUDE 'param.inc'

      COMMON /HEXC/ EHEAVY,COMCHX,HMASS,ZPROJ,IHEXC,LOPTU,LOPTL
      COMMON /HX1/ CIC,DELE,DEGL,DEGU,NU,NL,LU,LL
      COMMON /IX/ TC,TC32,IX
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /Z/ COKRA,RY,PI,EI,ZI

      X    = U/DELE
      X1   = X + IX
      X12  = X1*X1
      X1I  = 1.D0/X1
      X12I = 1.D0/X12

      SGM = HEXCS(N,LU,N,LL,
     *            HMASS,X1*DELE,ZPROJ,ZI-1,CIC,DELE) ! here CIC is positive because it's only used here

      IF (SGM .GT. SMX) SGM = SMX
      IF (IX.EQ.0.AND.U.LT.DELE) SGM = 0.D0

c      print*,N,LU,N,LL,
c     *            HMASS,X1*DELE,ZPROJ,ZI-1,CIC,DELE,sgm

      SVFHX1 = SGM * U *  DEXP(-U/TC) * COMCHX * X1/X
c      print*,SVFHX1
      IF(IX.EQ.1) SVFHX1 = SVFHX1 * DEGL/DEGU

      IF(SVFHX1.LT.0.D0) THEN
       IF (NDEBUG.GE.0) THEN
        PRINT  '(''SVFHX1 is NEGATIVE for '',3i6,'': X1= '',1pe10.3,
     *  /,''Sigma= '',1pe11.3,'' SVFHX1= '',1pe11.3,/,5(1pe11.3,1x)
     *  )',
     *  zi, N,LL, LU, x1, sgm, svfhx1,DELE,ix*1.0
        CALL BINCLOSE(1)
        STOP 'ERROR in SVFHX1'
       ELSE IF (NDEBUG.EQ.-1) THEN
        PRINT  '(''SVFHX1 is NEGATIVE for '',3i6,'': X1= '',1pe10.3
     *   )', zi, il, iu, x1
       ELSE
        SVFHX1 = 0.D0
       ENDIF
      ENDIF 

      RETURN
      END
