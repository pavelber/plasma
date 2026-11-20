                
************************************************************************

      FUNCTION VELEED(U,ICHECK)

cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Returns v*F(E) or F(E), where E is the electron energy      ****
****    and F(E) is the electron energy distribution                ****
**** input: U - energy
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)
      COMMON/PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     *   ,TEV232,RADIUS
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /IX/ TC,TC32,IX
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2

      VEL = 5.93D7*DSQRT(U)
      EED = 1.9028317D-8*VEL
      EED = EED*DEXP(-U/TC)/TC32

      IF (PT2.GT.1.D-10) 
     * EED=(1-PT2)*EED+PT2*1.9028317D-8*VEL*DEXP(-U/TEV2)/TEV232

      IF (BP1.GT.1.D-10) THEN
        EED=(1-BP1)*EED
        IF (BP.GT.1.D-10) THEN
          IF (U.GE.BLOW.AND.U.LE.BUPP)
     *      EED=EED+BP1*BHT
        ELSEIF (BP.LT.-1.D-10) THEN
          EED = EED+BP1*DEXP(-(U-BC)**2*COMCOG1)*COMCOG2
        ENDIF
      ENDIF

      IF (ICHECK.EQ.0) THEN
        VELEED = VEL*EED
      ELSE
        VELEED = EED
      ENDIF

      RETURN
      END
