
*****************************************************

**** allocatable array messages

      SUBROUTINE CHALL(ANAME,IFLAG)
      
      INCLUDE 'param.inc'

      CHARACTER*(*) ANAME
      INTEGER IFLAG

      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG

      
      
      IF (IFLAG.EQ.0) THEN
        IF (NDEBUG.EQ.6)
     *        PRINT*,' +++   Array ',ANAME,' allocated successfully'
      ELSE
        PRINT*," --- Couldn't allocate ",ANAME,': ',IFLAG
        STOP
      ENDIF
      
      RETURN
      END
