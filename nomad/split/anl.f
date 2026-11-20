

*******************************************************
* total Einstein coefficient from nl
* only works for H-like
*******************************************************
      REAL*8 FUNCTION ANL(N,L,ZI)
      IMPLICIT REAL*8(A-H,O-Z)
      INTEGER ZI

      AN = N
      AL = L
      GNL = 2.D0*(2.D0*AL+1.D0)
      ANL = 0.D0
      
      DO NLOW = 1,N-1
      
        F1 = 0.D0
        F2 = 0.D0
        
        DE = ZI*ZI*13.6057*(1.D0/NLOW/NLOW - 1.D0/AN/AN)
        
        IF (L.GT.0.AND.L.LT.NLOW+1) F1 = FNLNL(N,L,NLOW,L-1,DE,ZI)
        IF (L.LE.N-1.AND.L.LT.NLOW-1) F2 = FNLNL(N,L,NLOW,L+1,DE,ZI)
        
        ANL = ANL + 4.34D7*DE*DE/GNL*2.D0*
     *            ((2.D0*(AL-1.D0)+1.D0)*F1 + 
     *             (2.D0*(AL+1.D0)+1.D0)*F2 )
      
      ENDDO

      RETURN
      END
