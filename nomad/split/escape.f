

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

*** calculate escape factor from TRACE

      FUNCTION ESCAPE(TAU0,DAMP)
      IMPLICIT REAL*8 (A-H,O-Z)

        IF (TAU0.LT.0) THEN
          ESCAPE = 1.D0

        ELSE IF(DAMP.LT.0.005D0) THEN
          ESCAPE = .6355*(2d0-.411*DEXP(-2.841D-3*TAU0))
     *         /(1D0+.7207*TAU0**0.9747)

        ELSE IF(DAMP.LT.0.025D0) THEN
          ESCAPE = 1.038*(2.D0-1.028*DEXP(-2.677D-3*TAU0))
     *        /(1D0+.7407*TAU0**.9751)

        ELSE IF(DAMP.LT.0.1D0) THEN
          ESCAPE = 1.836*(2d0-1.448*DEXP(-1.607D-3*TAU0))
     *        /(1D0+.7188*TAU0**.9471)

        ELSE IF(DAMP.LT.0.25D0) THEN
          ESCAPE = 2.170*(2D0-1.532*DEXP(-2.809D-3*TAU0))
     *        /(1D0+.701*TAU0**.9066)

        ELSE IF(DAMP.LT.0.5D0) THEN
          ESCAPE = 1.71*(2D0-1.401*DEXP(-3.709D-3*TAU0))
     *        /(1D0+.6887*TAU0**.8313)

        ELSE IF(DAMP.LT.1.D0) THEN
          ESCAPE = 1.419*(2D0-1.274*DEXP(-3.859D-3*TAU0))
     *        /(1D0+.6651*TAU0**.7783)

        ELSE
          ESCAPE = 1.352*(2D0-1.24*DEXP(-3.995D-3*TAU0))
     *        /(1D0+.599*TAU0**.7587)
        ENDIF
        
        RETURN
        END
