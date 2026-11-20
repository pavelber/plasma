
******************************************

      SUBROUTINE DO_TIME(TEXT,IKEY)
      CHARACTER*(*) TEXT
      REAL*4 TIME
      INTEGER ITIM(3),IKEY
      
      CALL CPU_TIME(TIME)
c      CALL ITIME(ITIM)
      
      PRINT '(A,A,F16.2,A)',TEXT,": ",TIME," seconds"
      IF (IKEY.EQ.1) 
     *   WRITE (12,'(A,A,F16.2,A)') TEXT,": ",TIME," seconds"

      
      RETURN
      END
