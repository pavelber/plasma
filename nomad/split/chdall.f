
* ---- *

      SUBROUTINE CHDALL(ANAME,IFLAG)
      
      INCLUDE 'param.inc'

      CHARACTER*(*) ANAME
      INTEGER IFLAG
      
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG

      IF (IFLAG.EQ.0) THEN
        IF (NDEBUG.EQ.6)
     *        PRINT*,' $$$   Array ',ANAME,' deallocated successfully'
      ELSE
        PRINT*," --- Couldn't deallocate ",ANAME,': ',IFLAG
        STOP
      ENDIF
      
      RETURN
      END
