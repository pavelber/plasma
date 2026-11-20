

*******************************************************
***   integration upper limit calculation
      REAL*8 FUNCTION UPPLIM(UIL,T)
      IMPLICIT REAL*8(A-H,O-Z)

      IF (UIL.GT.T) THEN
        UPPLIM = 3.D0*UIL+2.D0*T
      ELSE
        UPPLIM = T*5.D0
      ENDIF

      RETURN
      END
