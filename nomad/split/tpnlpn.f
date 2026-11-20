
      REAL*8 FUNCTION TPNLPN(N)
      IMPLICIT REAL*8(A-H,O-Z)
      
      TPNLPN = 0.D0
      DO L = 0,N-1
        TPNLPN = TPNLPN + PNLPN(N,L)
      ENDDO
      
      RETURN
      END
