
********************************************************************
*** Random number seed
********************************************************************

      SUBROUTINE R_SEED(N)
      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER SEED,CLOCK
      
      ALLOCATABLE SEED(:)
      
      CALL RANDOM_SEED(size = n)
      ALLOCATE(SEED(N),STAT=IFLAG)
        CALL CHALL('SEED',IFLAG)
      
      CALL SYSTEM_CLOCK(COUNT=CLOCK)
      seed = clock + 37 * (/ (i - 1, i = 1, n) /)
      CALL RANDOM_SEED(PUT = seed)
      
      DEALLOCATE(SEED,STAT=IFLAG)
        CALL CHDALL('SEED',IFLAG)
      
      RETURN
      END
