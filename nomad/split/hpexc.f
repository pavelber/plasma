
********************************************
*** proton excitations
********************************************

      FUNCTION HPEXC(NUPP,LUPP,NLOW,LLOW,IIX)
      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER ZI,ZPROJ
      
      include 'param.inc'
      
      COMMON /HX1/ CIC,DELE,DEGL,DEGU,NU,NL,LU,LL
      COMMON /IX/ TC,TC32,IX
      COMMON /Z/ COKRA,RY,PI,EI,ZI
      COMMON /HEXC/ EHEAVY,COMCHX,HMASS,ZPROJ,IHEXC,LOPTU,LOPTL
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      
      IX = IIX
      
      NU = NUPP
      NL = NLOW
      LU = LUPP
      LL = LLOW
      
      IF (NU.EQ.NL) THEN
        DELE = DENLL(NU,LU,LL,ZI)
      ELSE
        DELE = DABS(13.6057D0*ZI*ZI*(1.D0/NL/NL-1.D0/NU/NU))
      ENDIF
      
      DEGL = 2.D0*(2.D0*LL + 1.D0)
      DEGU = 2.D0*(2.D0*LU + 1.D0)

      HPEXC = RATES(DELE,UPPLIM(DELE,TC),'HPEXC','SVFHX1',.TRUE.)
      
      RETURN
      END
