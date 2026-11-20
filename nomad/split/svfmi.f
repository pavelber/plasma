
**********************************************************************

      FUNCTION SVFMI(U)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This function calculates sigma*v for multiple ionization 
****    for consequent averaging over electron energy distribution
**** input: U - energy
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)

      INCLUDE 'param.inc'

      INTEGER ZI
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /MLTION/ CONSTMI,MMI
      COMMON /IX/ TC,TC32,IX
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2

      X = U/DELE
      SGM = CONSTMI*DLOG(X)/X**1.4D0
      SGM = SGM*(1.D0-2.D0*DEXP(-.7D0*X))
      IF(SGM.GT.SMX) SGM = SMX
      VEL = 5.93D7*DSQRT(U)
      IF (IBP.EQ.0) THEN
        EED = 1.9028317D-8*VEL
        EED = EED*DEXP(-U/TC)/TC32
      ELSEIF (IBP.EQ.1) THEN
        EED=BHT
      ELSEIF (IBP.EQ.2) THEN
        EED = DEXP(-(U-BC)**2*COMCOG1)*COMCOG2
      ENDIF
      SVFMI=SGM*VEL*EED
      IF (U.LT.DELE) SVFMI=0.D0
      IF(SVFMI.LT.0.D0) THEN
        PRINT  '(''SVFMI IS NEGATIVE for Z='',i4,''; m='',I4)', zi,MMI
        STOP 'ERROR in SVFMI: negative cross section'
      ENDIF 

      RETURN

      END
