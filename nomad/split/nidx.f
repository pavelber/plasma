
******************************************

      INTEGER*4 FUNCTION NIDX(NLONG,NU,NL)
      INTEGER*4 NLONG,NU,NL
      
c *** used to reduce dimension of PRAD      
      
      NIDX = (NL-1)*NLONG - NL*(NL-1)/2 + NU-NL
      
      RETURN
      END
