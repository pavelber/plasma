
*******************************************************
*** THIS IS EXCITATION NL,LL -> NU,LU
*******************************************************
      FUNCTION CNLH1(NU,LU,NL,LL,ZI)
      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER ZI,ZPROJ
      include 'param.inc'
      
c      COMMON /HX1/ CIC,DELE,DEGL,DEGU,NU,NL,LU,LL
      COMMON /IX/ TC,TC32,IX
c      COMMON /Z/ COKRA,RY,PI,EI,ZI
      COMMON /HEXC/ EHEAVY,COMCHX,HMASS,ZPROJ,IHEXC,LOPTU,LOPTL
      
      IF (NU.EQ.NL) THEN
        DELE = DENLL(NU,LU,LL,ZI)
      ELSE
        DELE = DABS(13.6057D0*ZI*ZI*(1.D0/NL/NL-1.D0/NU/NU))
      ENDIF
      
      CIC   = FNLNL(NU,LU,NL,LL,DELE,ZI)
      CNLH1 = VREGRA(TC,DELE,CIC)
      
      RETURN
      END
