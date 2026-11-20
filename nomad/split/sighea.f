

c ....................................................................
c    proton-H ionization and charge-exchange from the new book of Janev et al
c ....................................................................
      SUBROUTINE SIGHEA(SIGHHI,SIGCX,N,U)
      IMPLICIT REAL*8(A-H,O-Z)
      INCLUDE 'param.inc'
      INTEGER ZI
      DIMENSION B(3,8),A(4,6)

      DATA (B(1,J),J=1,8) /2.016D-3,3.7154D0,3.989D-2,3.1413D-1,
     *  2.1254D0,6.3990D3,6.1897D1,9.2731D3/
      DATA (B(2,J),J=1,8) /3.867D-3,1.8D0,7.1120D-3,1.2628D-3,
     *  2.0228D0,3.0389D3,9.0444D1,1.2716D3/
      DATA (B(3,J),J=1,8) /1.1167D-2,1.6314D0,7.1516D-3,4.6731D-3,
     *  1.8450D0,9.4587D2,6.9135D1,5.8954D2/

      DATA (A(1,J),J=1,6) /3.2345D0,2.3588D2,2.3713D0,3.8371D-2,
     *  3.8068D-6,1.1832D-10/
      DATA (A(2,J),J=1,6) /9.2750D-01,6.5040D3,2.0699D1,1.3405D-2,
     *  3.0842D-6,1.1832D-10/
      DATA (A(3,J),J=1,6) /3.7271D-01,2.7645D6,1.4857D3,1.5720D-3,
     *  3.0842D-6,1.1832D-10/
      DATA (A(4,J),J=1,6) /2.1336D-01,1.0000D10,1.3426D6,1.8184D-3,
     *  3.0842D-6,1.1832D-10/

      ! rescale energy to n^2*E in keV/amu
      U1 = N**2*U*1D-3
      
      SELECT CASE(N)
        CASE (4:)
          K = 3
          KX = 4
        CASE (1:3)
          K = N
          KX = N
      END SELECT
      
c      IF (N.GE.3) THEN
c        K = 3
c      ELSE
c        K = N
c      ENDIF
      
      SIGHHI = 1.D-16 * B(K,1)*N**4 *
     *  (
     *    U1**B(K,2)*DEXP(-B(K,3)*U1)/(1.D0+B(K,4)*U1**B(K,5)) +
     *    B(K,6)*DEXP(-B(K,7)/U1)*DLOG(1.D0+B(K,8)*U1)/U1
     *  )

      SIGCX = 1.D-16 * N**4 * A(KX,1) * DLOG(A(KX,2)/U1+A(KX,3)) /
     *   (
     *     1.D0 + A(KX,4)*U1 + A(KX,5)*U1**3.5D0 + A(KX,6)*U1**5.4D0
     *   )
       
      RETURN
      END
