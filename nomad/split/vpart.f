
c ....................................................................
      FUNCTION VPART(U,COEF,AMASS)
      IMPLICIT REAL*8(A-H,O-Z)
      
      VPART = DSQRT(COEF * 2.D0 * U / AMASS) * 29979245800.D0
      
      RETURN
      END
