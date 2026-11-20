
********************************************************************
*** total exc/dexc rate coefficient Cnl for an H-like nl state
*** for calculation of total collisional destruction
********************************************************************

      FUNCTION CNLH(N,L)
      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER ZI,ZPROJ
      
      include 'param.inc'
      
      COMMON /HX1/ CIC,DELE,DEGL,DEGU,NU,NL,LU,LL
      COMMON /IX/ TC,TC32,IX
      COMMON /Z/ COKRA,RY,PI,EI,ZI
      COMMON /HEXC/ EHEAVY,COMCHX,HMASS,ZPROJ,IHEXC,LOPTU,LOPTL
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      
      CNLH = 0.D0
      
      NU = N
      NL = N

c take into account (i) transition within the same n: l->l-1 and l->l+1
c (ii) nl->(n-1)(l-1), (iii) nl -> (n+1)(l+1)

      ! first delta_n <> 0
      
      EXCN1 = CNLH1(N+1,L+1,N,L,ZI) ! DELE is calculated inside CNLH1
      CNLH  = CNLH + EXCN1 ! excitation
      
      DXCN1 = CNLH1(N,L,N-1,L-1,ZI)*(2.D0*(L-1)+1.D0)/(2.D0*L+1.D0) ! deexcitation
      CNLH  = CNLH + DXCN1

      ! then delta_n=0 including protons
      IF (L.LT.N-1) THEN
        WNHIGH = CNLH1(N,L+1,N,L,ZI) ! DELE is calculated inside CNLH1
        CNLH = CNLH + WNHIGH
        ! protons
        IF (IHEXC.EQ.1) CNLH = CNLH + HPEXC(NU,L+1,NL,L,0)
      ENDIF

      IF (L.GT.0) THEN
        WNLOW = CNLH1(N,L,N,L-1,ZI)*(2.D0*(L-1)+1)/(2.D0*L+1) ! DELE is calculated inside CNLH1
        CNLH = CNLH + WNLOW
        ! protons
        IF (IHEXC.EQ.1) CNLH = CNLH + HPEXC(NU,L,NL,L-1,1)
      ENDIF
      
      RETURN
      END
