
********************************************************************
*** Einstein coefficient when the upper is nl
********************************************************************

      FUNCTION ARADNL(DELE,CIC,GLOW,L)
      IMPLICIT REAL*8 (A-H,O-Z)
      
      REAL*4 GLOW
      ARADNL = 4.34D7*DELE*DELE*GLOW*DABS(CIC)/2.D0/(2.D0*L+1.D0)
      
      RETURN
      END
