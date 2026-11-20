

***********************************************************************

      SUBROUTINE AGGR(NMIN0,NMAX,LAG,EI,EI1,ZI,POP,NGNG,DEIT,DEB)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here calculated are the energies of the aggregates, oscillator 
****    strengths and all related to aggregates
**** output parameters: EI1,NGNG,DEIT,LAG,NMAX
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER ZI!,ZII  ! ZII is needed not to spoil ZI
      CHARACTER QNMB*14,QNMB0*14

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0,PION,EI

      DIMENSION CIBM(NIMIN:NIMAX,NTRMS),NI(NIMIN:NIMAX,NTRMS),
     * NTRM(NIMIN:NIMAX)
     * ,ENRG(NIMIN:NIMAX,NTRMS),DEGN(NIMIN:NIMAX,NTRMS),
     * ENRG1(NIMIN:NIMAX,NTRMS)
     * ,POP(NDIM),NATRM(NIMIN:NIMAX),NTOTRM(NIMIN:NIMAX),
     * NTRM0(NIMIN:NIMAX)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS)
      DIMENSION ENRG0(NIMIN:NIMAX,NTRMS),QNMB0(NIMIN:NIMAX,NTRMS),
     * DEGN0(NIMIN:NIMAX,NTRMS)
     * ,KSI0(NIMIN:NIMAX,NTRMS),
     * KSIN0(NIMIN:NIMAX,NTRMS)
     * ,NI0(NIMIN:NIMAX,NTRMS)
      COMMON /DATA0/ ENRG0,DEGN0,KSI0,KSIN0
     *              ,NI0,QNMB0
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /NAG/NAGGROUT,NAGNAG(NIMIN:NIMAX)
      COMMON /NINP/ TINI,DT,NAGGOUT,Ndt,NCROSS,NDDEP,NDIREC,NMNPP,NOPAC
     * ,NSPECT,NSPZ,NEED
      COMMON /DMTRM/NM1,NM2,NMT   /DMNSN/NDIM1
      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /PI/ PION(NIMIN:NIMAX),QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /LAGGR/ LAGGR(NIMIN:NIMAX),NCONTL     
     *   /CIAG/ CIAG(NIMIN:NIMAX,NTRMS)
      COMMON /ZMEAN/ZMEAN,Z2MEAN,Z2ION,ELOSST,RLOSST,RRLOST
      COMMON /EFFTMP/EFFTMP,EFFRAD,GAMINS,NOSPCT,IPROWD,NEXCL,ILNSPL

      BOHR = 0.529177D-08
      RY = 13.6057D0

      LAG0 = LAG
      AZI  = ZI

**** Debye radius
      DEB = 7.435D2*DSQRT(TEV/(EDEN+Z2ION/EFFTMP))

**** ion-sphere radius **** due to Murillo & Weisheit, PhyRep 302,1(1998)
      RS = 0.620D0*(ZMEAN/EDEN)**0.333
**** if an ion is immersed into hydrogen plasma...
      IF (EDEN.GT.50*ADEN) RS = 0.620D0/EDEN**0.333
**** on the very first step, ZMEAN may sometimes be zero... therefore:
      IF (ZMEAN.EQ.0.D0) RS = 1.D-10

      SELECT CASE (NCONTL)
        
        CASE (0)                    ! Inglis-Teller
          DEIT = 1.3D-05*AZI**0.8D0*EDEN**0.266666667D0 
            
        CASE (1)
          DEIT = ZI*RY*BOHR/DEB     !  Debye-Huckel
          
        CASE (2)                    !  hybrid model
          IF (EDEN.GT.50*ADEN) THEN
            IZZ = 1
          ELSE
            IZZ = Z2ION
          ENDIF

          HYB = 7.435D2 * (         !  characteristic length
     *     DSQRT(EDEN/DSQRT(TEV**2+5.76e-30*EDEN**1.333)
     *     +IZZ/EFFTMP/TEV))**(-1)
          RK = RS/HYB
          DEIT = 3.D0*RY*ZI*BOHR/RK/RK/RS*((RK**3+1)**0.6666667-1.D0)

        CASE (3)                    !  ion-sphere
          DEIT = ZI*RY*BOHR/RS*1.5D0

        CASE(9)
          DEIT = 0.D0

        CASE DEFAULT 
          STOP 'ERROR: WRONG VALUE OF NCONTL'

      END SELECT

      IF (NDEBUG.EQ.5) DEIT = DEIT/10.D0


      EI1 = EI - DEIT         ! New ionization potential
      IF (EI1.LT.EI*.1D0) EI1=EI*.01D0  ! New IP can't be negative...

      IF (ZI.EQ.NSPMIN) THEN 
        WRITE (12,100) EDEN,CHDEN,DEB
        WRITE (12,*) ' Z  NTRM  NATRM  NTOTRM      IP       DEIT     RS'
      ENDIF

100   FORMAT(/,'EDen =',1PE10.3,2x,'ChDen =',1PE10.3,2x,'R(Debye) =',
     * 1PE10.3)

      IF (EI1.LT.0.D0) THEN 
        IF (DABS(POP(NMT(ZI,1))).LT.1.D-15) THEN
          EI1 = 1.D0
          PRINT '(a,i3,a)','   @*@*@*@ IP Lowering > IP for Z =',ZI,
     *     ' but ground state''s POP < 1D-15'
        ELSE
          PRINT '(a,i3,a)','   @*@*@*@ IP Lowering > IP for Z =',ZI
          STOP 'ERROR: Do you REALLY have such a huge density?..'
        ENDIF
      ENDIF

      IF(NTRM0(ZI).EQ.1) THEN     ! this excludes NUCLEUS always!!!
        ENRG1(ZI,1) = EI1         ! and ions with only g.s.
        NGNG = 0
        RETURN
      ENDIF

      IF (NAGGOUT.LT.0) THEN        ! determine maximal non-aggregate
        NHIGH = NTRM0(ZI)
      ELSE IF(ZI.LT.NUCCH+1) THEN
        NHIGH = NTRM0(ZI)-1
      ENDIF 

c      print '(i3,E19.8,I5,E19.8)',zi,ei1,nhigh,ENRG0(ZI,NHIGH)

      IF(EI1.GT.ENRG0(ZI,NHIGH)) GOTO 24   ! go to aggregate

25    DO J1 = NHIGH,1,-1
c      print '(i3,i8,E12.3,I5,E12.3)',zi,j1,ENRG(ZI,J1),nhigh,EI1

        IF(ENRG0(ZI,J1).LE.EI1) THEN
        
         NAGGROUT = 2
         LAG = J1          ! this level becomes the LAST one
         IF (LAG0-J1) 20,16,21
20       CALL TOTDIM(NSPMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT)

         DO J2 = NDIM1,NMT(ZI,J1)+1,-1    ! New levels appear and all levels
           PP = POP(J2-J1+LAG0)           ! from the NEW list get old
           POP(J2) = PP                   ! populations
         ENDDO

         DO J2 = LAG0+1,J1
           PRINT '(a,i2,"/",i3.3,3x,a)','       >>> Level APPEARED: ',
     *      ZI,J2,QNMB0(ZI,J2)
           POP(NMT(ZI,J2)) = 0.D0
         ENDDO

         LAG = J1

         IF (LAG.EQ.NTRM0(ZI).AND.NAGGOUT.GE.0) THEN
           NGNG = 1
           GOTO 24
         ELSE
           NGNG = 0
           GOTO 16
         ENDIF
         
21       PC = 0.D0
c        CALL TOTDIM(NSPMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT) !???
         DO J2 = J1+1,LAG0
           PRINT '(a,i2,"/",i6.6,3x,a," * POP = ",1PE14.7)',
     *      '       <<< Level DISAPPEARED: ',ZI,J2,QNMB0(ZI,J2),
     *      POP(NMT(ZI,J2))
           PC = PC+POP(NMT(ZI,J2))            ! collects lost populations
         ENDDO

         CALL TOTDIM(NSPMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT)

         DO J2=NMT(ZI,J1)+1,NDIM1       ! all levels from the NEW list 
           PP = POP(J2+LAG0-J1)         ! get old populations
           POP(J2) = PP
         ENDDO
           
         IF (ZI.LT.NSPMAX) POP(NMT(ZI+1,1)) = POP(NMT(ZI+1,1)) + PC
         LAG  = J1
         NGNG = 0
         GOTO 16
        ENDIF

      ENDDO

24    IF (NAGGOUT.LT.0) GOTO 16

      NMAX = ZI*DSQRT(RY/DEIT)
      IF (NMAX.LT.NMIN0) GOTO 25
      LAG = NTRM0(ZI)
      DEGN(ZI,LAG) = 0.D0

      S=0.

      DO NW = NMIN0,NMAX
        ANW = NW
        S = S + ANW*ANW*ANW*LAGGR(ZI)
        DEGN(ZI,LAG) = DEGN(ZI,LAG)+ANW*ANW*LAGGR(ZI)
      ENDDO

****  LAGGR takes into account non-hydrogenity  ************
      NI(ZI,LAG) = S / DEGN(ZI,LAG)

      IF (NAGGOUT.EQ.1) THEN           ! aggr energy is the average
        ENRG(ZI,LAG)= EI-LAGGR(ZI)*13.6058D0*ZI*ZI*
     *   (NMAX +1 - NMIN0)/DEGN(ZI,LAG)
      ELSE IF (NAGGOUT.EQ.2) THEN       ! aggr energy is the min-max average
        ENRG(ZI,LAG)= EI-13.6058D0*ZI*ZI*(1./(NMIN0+1)**2+1./NMAX**2)/2.
      ENDIF

      ENRG1(ZI,LAG) = EI1 - ENRG(ZI,LAG)

      IF (ENRG(ZI,LAG).GT.EI1) THEN
        ENRG(ZI,LAG) = ENRG0(ZI,LAG)
        DEGN(ZI,LAG) = DEGN0(ZI,LAG)
        GOTO 25
      ENDIF

      DO I = 1, LAG - 1
        S = 0.D0 

        DO NW = NMIN0, NMAX
          ANW = NW
           YU = ANW*ANW - NI(ZI,I)*NI(ZI,I)
          QYU = ANW/YU
            S = S + QYU**3
        ENDDO

        WCI = 1.96 * S * NI(ZI,I)
        CIAG(ZI,I) = -WCI
      ENDDO

      WRITE (QNMB(ZI,LAG),'('' Aggr.Zsp:  '',I2)') ZI
      NAGGROUT=0
      NGNG=1

      CALL TOTDIM(NSPMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT) 

      IF (LAG0.EQ.LAG) GOTO 16
      DO J2 = NDIM1,NMT(ZI,LAG)+1,-1
        PP = POP(J2-LAG+LAG0)
        POP(J2) = PP
      ENDDO

      DO J2=LAG0+1,LAG
        PRINT '(a,i2,"/",i3.3,3x,$)','       >>> Level APPEARED: ',
     *   ZI,J2
        IF (J2.EQ.LAG) THEN
          PRINT '(a)',QNMB(ZI,J2)
        ELSE
          PRINT '(a)',QNMB0(ZI,J2)
        ENDIF
        POP(NMT(ZI,J2))=0.D0
        ENDDO

16    WRITE (12,101) ZI,NTRM(ZI),NATRM(ZI),NTOTRM(ZI),EI,DEIT,RS,RK
101   FORMAT (i3,i5,i7,i8,F10.3,F10.3,1PE10.3,0P,F10.3)
      RETURN
      END
