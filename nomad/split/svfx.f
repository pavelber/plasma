
***********************************************************************
      FUNCTION SVFX(U)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This function calculates sigma*v for excitation or
****    deexcitation for consequent averaging over
****    electron energy distribution
**** input: U - energy
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)
      INTEGER ZI,IX
      CHARACTER QNMB*14

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0,PION

      DIMENSION DEGN(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * ENRG(NIMIN:NIMAX,NTRMS)
      DIMENSION ENRG1(NIMIN:NIMAX,NTRMS),NI(NIMIN:NIMAX,NTRMS),
     * NTRM(NIMIN:NIMAX),NTRM0(NIMIN:NIMAX),
     * NATRM(NIMIN:NIMAX),NTOTRM(NIMIN:NIMAX)

      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /IX/ TC,TC32,IX
      COMMON /EXCF/ A,B,C,D,E,F,NXN
      COMMON /PI/ PION(NIMIN:NIMAX),QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /EXCOM/ CEXREG
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG



****  CONST = 4*PI*A0**2*(RY**2)*2PI/SQRT(3) = 2.36D-13 (in CEXREG) ****
****  CONST1 = PI*A0**2*RY = 1.20D-15                               ****
      X    = U/DELE
      X1   = X + IX
      X12  = X1*X1
      X1I  = 1.D0/X1
      X12I = 1.D0/X12
c      Y1=X*DELE/Ry

**** CALCULATION OF COLLISION STRENGTH OR CROSS SECTION *****
      SELECT CASE (NXN)

       CASE(-1:0)
        SGM = CEXREG*GAUNT(X1)/X1  !VRegemorter
        GOTO 56

       CASE (1)           ! Itikawa
        OM = A + B/X1 + C/X12 + D/X12/X1 + E*DLOG(X1)

       CASE (2)           ! Itikawa
        FEXP = DEXP(-F*X1)
        FEXP2 = FEXP*FEXP
        OM = A/X12+B*FEXP+C*FEXP2+D*FEXP2*FEXP+E*FEXP2*FEXP2

       CASE (3)           ! Yuri
        SGM = A/X1/(B+X12)+C/X12/(D+X12)
        GOTO 56

c       CASE (4)           ! Berrington e.a. ADNDT,33,195(1985)
c        Y12=Y1*Y1
c        OM=A+B/Y1+C/Y12+D/Y12/Y1+E/Y12/Y12+F*DLOG(Y1)

       CASE (5)           ! <-----CROSS SECTION !!!!!!!!!!!!!!!!!!
        SGM = A*X1I+B*X12I+C*X1I*X12I+D*X12I*X12I+E*DLOG(X1)*X1I
        GOTO 56

       CASE (6)           ! Sampson
        OM = 1.3333D0*A*LOG(X1) + C + D/(B+X1)**F + E/(B+X1)**(F+1)

       CASE (7)           ! Sampson
        OM = 1.55D0*A*LOG(X1) + C + D/(B+X1)**F + E/(B+X1)**(F+1)
        SS = NUCCH-1.2D0
        IF (A.LT.0.1D0) SS=NUCCH-2.D0
        OM = OM/SS/SS

       CASE (8)           ! <-----CROSS SECTION !!!!!!!!!!!!!!!!!!
c        U2=U*U
        SGM = (B+X1*E+X12*C)/(A+X12)/X1**D      ! is this a correct formula???
        GOTO 56

       CASE (9)           ! Sampson ADNDT,28,299(1983)
        OM = 1.333333D0*A*LOG(X1)+C+D/(B+X1)**F+E/(B+X1)**(F+1)
        SS = NUCCH
        IF (A.GE.0.1D0) THEN
          SS = NUCCH+0.2D0
        ELSE IF (A.LE.0.01D0) THEN
          SS = NUCCH-0.2D0
        ENDIF
        OM = OM/SS/SS

       CASE (10)           ! Sampson ADNDT,28,279(1983)
        OM = 1.55*A*LOG(X1)+C+D/(B+X1)**F+E/(B+X1)**(F+1)
        SS = NUCCH-.65D0
        OM = OM/SS/SS

       CASE (11)           ! Dima's sdf
        SGM=(C+B*X1+A*X12)/(X1+D)**4/X1**E
        GOTO 56

       CASE (12)           ! Li-like ions PRA 56, 3726 (1997)
        SGM = 8.797D-17*(NUCCH - A)**(B - 4.D0)
        SGM = SGM * (C + D/X1 + E/X12 + F*DLOG(X1))/X1
        GOTO 56
        
       CASE (16)            ! a-la splines with Gauss functions 0..1
        ALPHA = 0.9899495D0 * DSQRT(F/(F - 1.D0)) ! numerical coefficient is 0.7 * dsqrt(2)
        XN = DSQRT((X1-1.D0)/(X1+F))*ALPHA
        E1 = 1.D0/E
        SGM = (A*DEXP(-XN*XN*E1) +
     &         B*DEXP(-(XN-0.333D0)**2*E1) +
     &         C*DEXP(-(XN-0.666D0)**2*E1) +
     &         D*DEXP(-(XN-1.000D0)**2*E1)) / X1
     
        GOTO 56
       
       CASE (20)            ! high-n H-like levels
         Y = X1*DELE/ENRG1(ZI,IL)
         SGM = A*B*C/X1*DELE*D*(E*Y/(1+Y)+F*DLOG(1+Y))
         GOTO 56

       CASE (21)            ! dipole-allowed from HeI NIFS
         OM = (A*DLOG(X1)+B+C*X1I+D*X12I+E*X1I*X12I)*(X1+1.D0)/(X1+F)

       CASE (22)            ! dipole-forbidden from HeI NIFS
         OM = (A+B*X1I+C*X12I+D*X1I*X12I)*X12/(X12+E)

       CASE (23)            ! spin-forbidden from HeI NIFS
         OM = (A+B*X1I+C*X12I+D*X1I*X12I)/(X12+E)

      END SELECT

      SGM=1.2D-15*OM/DEGN(ZI,IL)/X1/DELE
      
  56  CONTINUE
  
c      if (zi.eq.1.and.il.eq.1.and.iu.eq.2.and.ix.eq.0) print*,U,SGM

      IF (SGM .GT. SMX) SGM = SMX
c      IF (SGM .GT. SMX) print*,zi,il,iu,SGM
c      VEL = 5.93D7*DSQRT(U)
c      EED=1.9028317D-8*VEL
c      EED=EED*DEXP(-U/TC)/TC32
c      if(ibp.eq.1) eed=bht
      IF (IX.EQ.0.AND.U.LT.DELE) SGM=0.D0
      SVFX = SGM * U *  DEXP(-U/TC) * COMCOE *X1/X
      IF (IBP.EQ.1) THEN
        SVFX = SGM * 5.93D7 * DSQRT(U) * BHT * X1/X
      ELSEIF (IBP.EQ.2) THEN
        SVFX = SGM * 5.93D7 * DSQRT(U) * 
     *           DEXP(-(U-BC)**2*COMCOG1)*COMCOG2 * X1/X
      ENDIF

c      SVFX = SGM * VEL * EED * X1/X

      IF(IX.EQ.1) SVFX = SVFX * DEGN(ZI,IL)/DEGN(ZI,IU)


      IF(SVFX.LT.0.D0) THEN
       IF (NDEBUG.GE.0) THEN
        PRINT  '(''SVFX is NEGATIVE for '',3i6,'': X1= '',1pe10.3,
     *  /,''Sigma= '',1pe11.3,'' SVFX= '',1pe11.3,/,5(1pe11.3,1x)
     *  )',
     *  zi, il, iu, x1, sgm, svfx,a,b,c,d,e
        IF (il.gt.NTRM(ZI)) print *, 'Lower AI:',il-NTRM(ZI)
        IF (iu.gt.NTRM(ZI)) print *, 'Upper AI:',iu-NTRM(ZI)
        CALL BINCLOSE(1)
        STOP 'ERROR in SVFX'
       ELSE IF (NDEBUG.EQ.-1) THEN
        PRINT  '(''SVFX is NEGATIVE for '',3i6,'': X1= '',1pe10.3
     *   )', zi, il, iu, x1
       ELSE
        SVFX = 0.D0
       ENDIF
      ENDIF 

      RETURN
      END
