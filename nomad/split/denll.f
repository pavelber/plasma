
*******************************************************
*** energy difference between nl1 and nl2 in hydrogen-like ions
*** order of l's is not important
*******************************************************

      FUNCTION DENLL(N, L1, L2, ZI)
      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER ZI

      RY =13.6057D0
      ALPHA = 0.00729927D0
      
      
      LI = L1
      J1 = LI + 0.5D0
      J2 = LI - 0.5D0
      GJ1 = 2.D0*J1 + 1
      GJ2 = 2.D0*J2 + 1
      DE1 = 4.D0*N/(J1+0.5D0) - 3
      DE2 = 4.D0*N/(J2+0.5D0) - 3

      IF (LI .EQ. 0) THEN
        DENLI = DE1
      ELSE
        DENLI = ( GJ1 *DE1 + GJ2*DE2 )/ (GJ1+GJ2)
      END IF

      DENL1 = DENLI
      LI = L2
      J1 = LI + 0.5D0
      J2 = LI - 0.5D0
      GJ1 = 2.D0*J1 + 1
      GJ2 = 2.D0*J2 + 1
      DE1 = 4.D0*N/(J1+0.5D0) - 3
      DE2 = 4.D0*N/(J2+0.5D0) - 3
      IF (LI .EQ. 0) THEN
        DENLI = DE1
      ELSE
        DENLI = ( GJ1 *DE1 + GJ2*DE2 )/ (GJ1+GJ2)
      END IF
      DENL2 = DENLI

      DENLL = DABS(-0.25D0*ALPHA*ALPHA*RY*(ZI**4)/(N**4)*(DENL2-DENL1)) !IN EV

      RETURN
      END
