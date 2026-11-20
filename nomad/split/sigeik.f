
***********************************************************************
****
**** this block is for proton-impact processes
****
****

      FUNCTION SIGEIK(ZI,IU,IL,U,H1,H2,H3,H4,H5)
      IMPLICIT REAL*8(A-H,O-Z)
      INCLUDE 'param.inc'
      INTEGER ZI
      REAL*4 H1,H2,H3,H4,H5
      
      ! scale energy to keV
      
      U1 = U*1.D-3
      
      SIGEIK = H1/U1    + H2/U1**2 +
     *         H3/U1**3 + H4/U1**4 +
     *         H5*DLOG(U1)/U1
      
      ! fits were for pi*a0^2
      
      SIGEIK = SIGEIK * 8.79735D-17

      RETURN
      END
