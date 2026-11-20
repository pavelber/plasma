
      REAL*8 FUNCTION make_random(a)
      REAL*8 a
      INTEGER*8 i
      
      i = a * 1d10
      make_random = dabs(a * 1d10 - i)
      
      RETURN
      END
