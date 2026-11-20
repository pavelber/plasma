
*******************************************************
*** van Regemorter rate from Salzmann's book      
*******************************************************

      FUNCTION VREGRA(TEV,DELE,CIC)
      IMPLICIT REAL*8 (A-H,O-Z)
      
      RY = 13.6057D0
      Y = DELE/TEV
            
      VREGRA = 3.2D-7*(RY/TEV)**1.5D0*DABS(CIC)*DEXP(-Y)/Y*
     *         0.2757D0*E1INT(Y)  ! 0.2757 = DSQRT(3)/2/PI
      
      RETURN
      END
