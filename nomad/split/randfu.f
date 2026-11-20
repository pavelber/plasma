****************************************
      REAL*8 FUNCTION RANDFU(A,ZI)
      REAL*8 R(5,5),A,RANDNR
      INTEGER ZI
      EXTERNAL RANDNR
      
c      CALL RANDOM_NUMBER(R)
      
*** +- 20%
c      RANDFU = 1.D0 + (0.5D0 - R(1,1))/2.5D0
*** +- 30%
c      RANDFU = 1.D0 + (0.5D0 - R(1,1))*0.6D0
*** factor of 10 (but careful: it's on a log scale)
c      RANDFU = 10.D0**((0.5D0 - R(1,1))*2.D0)
c      print*,randfu
c      IF (K.EQ.1) THEN
c         RANDFU = 1.D0
c      ELSE


        RANDFU = RANDNR(A)
c        IF(ZI.NE.4) RANDFU = 1.D0

c      ENDIF
      
      
      RETURN
      END
