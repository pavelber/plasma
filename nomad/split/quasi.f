

************************************************************************

      SUBROUTINE QUASI

cccccccccccccccccccccccccc
**** Basic subroutine ****
cccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)
      EXTERNAL SVFI3B,SVFX,SVFRR,SVFMI,FCT,RANDFU


      INCLUDE 'param.inc'


      INTEGER ZI,ZIM,ZPROJ
      LOGICAL LOGTDP,LOGBM,LOGIPR,LOGELM,LASER,LRESCL,LRRRJ,LRAND
     * ,LAS_ON,FILEEX,LAS_CHNG,LAS_OLD,LASWASON,LSKIP
      CHARACTER QNMB*14,QNMB0*14,ANSW*1,FNAME1*18,FNAME2*18,LTEMP*1,FNAMER*12
c      CHARACTER FNRATE*27

      REAL*4 XCF,XCF0,BSMP0,BSMP,RR,RR0,EXCIH,CI,ROBI,ROB3B,ROBRR,DRMS,DCAIM,TOTRAD,COLEAV
c     *       ,PROB3B,PROBDC,PROBAI,PROBI

      REAL*4 DEGN,CIBM,DEGN0,PION
c      REAL*4 PROBRR,PROBEX,PRAD,PROBDR,PICOR ! if not REAL*8, the steady solution is not stable for pop < 1e-8
      REAL SECOND
      

      DIMENSION POPT(NIMIN:NIMAX),
     * NMAX(NIMIN:NIMAX),
     * NZ(NIMIN:NIMAX)
c     * ,POPTLTE(NIMIN:NIMAX),POPTCE(NIMIN:NIMAX),POPTST(NIMIN:NIMAX)
      DIMENSION ENRG(NIMIN:NIMAX,NTRMS),DEGN(NIMIN:NIMAX,NTRMS),
     * NI(NIMIN:NIMAX,NTRMS),PION(NIMIN:NIMAX),
     * ENRG1(NIMIN:NIMAX,NTRMS),EI1(NIMIN:NIMAX),
     * NTOTRM(NIMIN:NIMAX)
     * ,CIAG(NIMIN:NIMAX,NTRMS),DEIT(NIMIN:NIMAX)
      DIMENSION POPLTE(NIMIN:NIMAX,NTRMS),
     *   POPCE(NIMIN:NIMAX,NTRMS),ENEAR(NIMIN:NIMAX,NTRMS)
      DIMENSION POPST(NDIM),POP(NDIM)
      DIMENSION NTRM(NIMIN:NIMAX),NTRM0(NIMIN:NIMAX),NATRM(NIMIN:NIMAX)
      DIMENSION PICOR(NIMIN:NIMAX),
     * PROBRR(NIMIN:NIMAX,NTRMS,NTRMS)
      DIMENSION PROBEX(NIMIN:NIMAX,NTRMS,NTRMS)
     * ,PRAD(NIMIN:NIMAX,NTRMS*(NTRMS-1)/2),PROBDR(NIMIN:NIMAX,1)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS),
     * NAGNAG(NIMIN:NIMAX)
      DIMENSION A1(NIMIN:NIMAX),B1(NIMIN:NIMAX),C1(NIMIN:NIMAX),
     * KSI(NIMIN:NIMAX,NTRMS)
     * ,KSIN(NIMIN:NIMAX,NTRMS)
c     * ,FCTRL(0:20)
      DIMENSION ENRG0(NIMIN:NIMAX,NTRMS),QNMB0(NIMIN:NIMAX,NTRMS),
     * DEGN0(NIMIN:NIMAX,NTRMS)
     * ,KSI0(NIMIN:NIMAX,NTRMS),
     * KSIN0(NIMIN:NIMAX,NTRMS)
     * ,NI0(NIMIN:NIMAX,NTRMS),
     * LNTRMC(NIMIN:NIMAX),LOPT(NIMIN:NIMAX,NTRMS)
      DIMENSION ELOSS(NIMIN:NIMAX),RLOSS(NIMIN:NIMAX),ELEVLO(NDIM)
      DIMENSION CIBM(NIMIN:NIMAX,NTRMS)

      DIMENSION XCF(:,:,:),XCF0(:),ROBI(:,:),ROB3B(:,:),ROBRR(:,:),POPMAR(:),
     * PROBDC(:,:,:),PROBAI(:,:,:),OLDAMT(:,:,:),TAUNUL(:,:),RR(:,:,:,:),RR0(:),
     * COLEAV(:),TOTRAD(:),PROB2I(:,:),BSMP(:,:,:,:),BSMP0(:),PROBI(:,:,:),PROBPI(:,:,:),
     * PROB3B(:,:,:),EXCIH(:,:,:,:),CI(:,:),DRMS(:,:),ROBDR(:,:),DCAIM(:,:,:)

      EQUIVALENCE (POPLTE,COMP)

      COMMON /COMP/ COMP(NIMIN:NIMAX,NTRMS)
      COMMON /DATA0/ ENRG0,DEGN0,KSI0,KSIN0
     *              ,NI0,QNMB0
      COMMON /RREC/ 
     *  EXTRA(NIMIN:NIMAX,NTRMS),EXTRA0(NIMIN:NIMAX,NTRMS) 
     *       /RRCS/RXX(5),PH(6,0:5,5),NHYD,LHYD
     *       /NZ/ NUCCH,NZ,NMIN(NIMIN:NIMAX) 
     *       /PI/ PION,QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /IONIZ/ A1,B1,C1,KSI,KSIN
      COMMON /DMTRM/ NM1,NM2,NMT
      COMMON /LAGGR/ LAGGR(NIMIN:NIMAX),NCONTL
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /KSI/ AA,BB,CC,UIL,BS,KS,IION
      COMMON /TDPAR/ TEA,TEB,TEC,DENA,DENB,DENC,DEND,EDENA,EDENB,EDENC
     * ,EDEND,BCA,BCB,BCC,BPA,BPB,BPC,BFWA,BFWB,BFWC
     * ,TEV2A,TEV2B,TEV2C,PT2A,PT2B,PT2C
      COMMON /BEAM/ BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /CT/ T,TEND
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /CI/ DELE,CIC,IL,IU
      COMMON /DMNSN/ NDIM1
      COMMON /NINP/ TINI,DT,NAGGOUT,Ndt,NCROSS,NDDEP,NDIREC,NMNPP,NOPAC
     * ,NSPECT,NSPZ,NEED
      COMMON /NAG/ NAGGROUT,NAGNAG
      COMMON /CE/ PRAD,PICOR,PROBEX,PROBRR,PROBDR
      COMMON /IX/ TC,TC32,IX
      COMMON /SCALE/ DSCL,SCL /SOURCE/ SRCAMP,TIMEND,ISOURC,ISRCLV
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /TOLER/ TOLII,TOLSI,TOLSM
      COMMON /EXCF/ EXCF(6),NXN
      COMMON /EXTDEP/ TIMEDP(NPI),TEMPDP(NPI),DENIDP(NPI),DENEDP(NPI)
     *  ,PCBEAM(NPI),CNBEAM(NPI),FWBEAM(NPI),RADIDP(NPI),XTR(NPI)
      COMMON /CIAG/ CIAG
      COMMON /MLTION/ CONSTMI,MMI
      COMMON /NNION/NNION(NIMIN:NIMAX,NATRMS)
      COMMON /pop/ pop
      COMMON /ZMEAN/ZMEAN,Z2MEAN,Z2ION,ELOSST,RLOSST,RRLOST
      COMMON /EFFTMP/ EFFTMP,EFFRAD,GAMINS,NOSPCT,IPROWD,NEXCL,ILNSPL
      COMMON /INTEGR/ AMAT(NDIM,NDIM)
      COMMON /EXCOM/ CEXREG
      COMMON /IONCOM/ CI3BI,CI3BR
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2
      COMMON /MAINQU/ NFILEV(NIMIN:NIMAX,NTRMS)
      COMMON /EXTINP/ EXTINP(NEXTIN,5), ALASER(NEXTIN,0:8), NEXTRN, 
     *    NLASTR, LASER
      COMMON /READQU/ IADENZ
      COMMON /FBSPCT/ FBEUPP,FBELOW,IFBSPR,IFBPNT,IEFFI
      COMMON /PLANCK/ PLANCK,TEMPLN
      COMMON /HEXC/ EHEAVY,COMCHX,HMASS,ZPROJ,IHEXC,LOPTU,LOPTL
      COMMON /RRNL/ RRNL(20,0:19,6),LRRRJ
      COMMON /QONLY/ FDEVSS
      COMMON /ENEAR/ ENEAR

c      DATA FCTRL/1.D0,1.D0,2.D0,6.D0,24.D0,120.D0,720.,5040.,40320.,
c     *   362880.,3628800.,39916800.,4.790016D+08,6.227020D+09,
c     *   8.717829D+10,1.307674D+12,2.092279D+13,3.556874D+14,
c     *   6.402373D+15,1.216451D+17,2.432902D+18/


      ALLOCATABLE FBSPCT(:),FBZ(:,:),POPMAR,COLEAV,TOTRAD,PROB2I,BSMP,BSMP0,RR,RR0,EXCIH,CI
      ALLOCATABLE XCF,XCF0,ROBI,ROB3B,ROBRR,ROBDR,PROBDC,PROBAI,OLDAMT,TAUNUL,PROBI,PROB3B,DRMS,DCAIM,PROBPI

      IF (NOPAC.GT.0) THEN
        ALLOCATE(OLDAMT(NIMIN:NIMAX,NTRMS,NTRMS),STAT=IFLAG)
        CALL CHALL('OLDAMT',IFLAG)
        OLDAMT = 0.D0
      ENDIF
        
        
c      ALLOCATE(PROB2I(NIMIN:NIMAX,NTRMS))

**** some fundamental constants

      PI     = 3.141592654D0
      SQRTPI = 1.772453851D0
      HPLNCK = 6.626D-27
      SLIGHT = 2.99792458D10
      ALN2   = 0.69314718D0
      SQLN2  = 0.832554611D0
      TWOLN2 = 1.38629436D0
      ALFINE = 7.297353D-3
      AZERO  = 0.529177D-8
      CKRAM  = 64.D0*PI/3.D0/DSQRT(3.D0)*ALFINE*AZERO*AZERO
      BOHR   = 0.529177D-08
      ENAT   = DEXP(1.D0)
      SQRENA = DSQRT(ENAT)
      PMASS  = 938271998.D0 ! proton mass in eV
      EMASS  = 510999.D0 ! electron mass in eV
      EVTOHZ = 2.417989262D14

      LOGELM   = NELMAX.EQ.NSPMAX
      LAS_CHNG = .FALSE.
      LASWASON = .FALSE.
      
      POPCE = 0.D0
      POPST = 0.D0

**** defining printout rate ****

        KIPR = 1
        IF (IPR.EQ.2) KIPR = 5
        IF (IPR.EQ.3) KIPR = 10
        IF (IPR.EQ.4) KIPR = 20
        T = 0.D0

****   SETTING INITIAL COMPOSITION AND OPENING FILES TO WRITE  ****
****   THE OUTPUT INFORMATION FOR LEVELS/TERMS                 ****

        TOT = 0.D0
        DO K1 = NSPMIN,NSPMAX
c          print*,NTOTRM(K1)
          DO K2 = 1,NTOTRM(K1)
            K21 = K2
            IF (K2.GT.NTRM(K1)) K21 = K2 - NTRM(K1) + NNTRMS
c            print*,COMP(K1,K21)
            POP(NMT(K1,K2)) = COMP(K1,K21)
            TOT = TOT + POP(NMT(K1,K2))
          ENDDO
        ENDDO

        IF(DABS(TOT-1.D0) .GT. 1.D-3 .AND. ISOURC .EQ. 0) THEN
          PRINT '(''** TOTAL POPULATION not EQUAL 1!!! : '',1PD10.3)',
     *      TOT
          STOP 'ERROR in READIN: Please, check initial composition ...'
        ENDIF

*** setting initial Ne for pure atomic case

        IF(POP(NMT(NSPMIN,1)).EQ.1.D0) THEN
c          POP(NMT(NSPMIN,1))   = 0.999999999D0
c          POP(NMT(NSPMIN+1,1)) = 0.000000001D0
          POP(NMT(NSPMIN+1,1)) = 1D-12
          POP(NMT(NSPMIN,1))   = 1D0-POP(NMT(NSPMIN+1,1))
        ENDIF

      IF (DABS(EFFRAD).LT.1.D-20) EFFRAD = 2.D0

*** Reading the number of points in spectrum output ****
*** and making the header in intint.dat

      ITOTLN = 0
      IF (NSPECT .NE. 0) THEN
        OPEN (19,FILE='SPECTR.INP')
        READ (19,*) TMPS1,WLLOW,WLUPP,NOSPCT
        ISPCTR=IABS(NOSPCT)
        INTFND = 0

        DO
          READ (19,*,END=10,ERR=10) TMP1,TMP2,TMP3,TMP4,WL,TMP5
          IF (TMP1.EQ.0.D0) EXIT
          ITOTLN = ITOTLN + 1
          IF (WL.LT.0.D0) THEN 
            IF (-WL.LT.WLLOW.OR.-WL.GT.WLUPP) CYCLE
            WRITE (26,'(1X,F10.6,A,$)') -WL,'_'
            INTFND = 1
          ENDIF
        ENDDO

10      CLOSE (19)
        IF (INTFND.EQ.0) THEN 
          CLOSE (26,STATUS='DELETE')
        ELSE
          WRITE (26,*) ' '
        ENDIF
      ENDIF

c      IF (NDDEP.LE.1) THEN
c        TIMEND = TINI + NDT * DT
c      ELSE
c        TIMEND = TIMEDP(NDT+1)
c      ENDIF

**********************************************************
*************           Main DO-loop           ***********
**********************************************************

      DO K=1,NDT
      
      PRINT '(/,A,/)', ' ############################################## '
      WRITE (*,'(A27,i4,a4,i4)') ' +++ MAIN LOOP +++ Step No. ',K,' of ',NDT

      IRUN = 0
      LSKIP    = .FALSE.

      ENEAR = 1.E30

      ALLOCATE(PROBI(NIMIN:NIMAX,NTRMS,NTRMS),STAT=IFLAG)
        CALL CHALL('PROBI',IFLAG)
      ALLOCATE(COLEAV(NDIM),STAT=IFLAG)
        CALL CHALL('COLEAV',IFLAG)
      ALLOCATE(PROBDC(NIMIN:NIMAX,NTRMS,NATRMS),STAT=IFLAG)
        CALL CHALL('PROBDC',IFLAG)
      ALLOCATE(TOTRAD(NDIM),STAT=IFLAG)
        CALL CHALL('TOTRAD',IFLAG)
      ALLOCATE(PROBAI(NIMIN:NIMAX,NTRMS,NATRMS),STAT=IFLAG)
        CALL CHALL('PROBAI',IFLAG)


      IF (NOPAC.NE.0) THEN 
        ALLOCATE(TAUNUL(NIMIN:NIMAX,NTRMS*(NTRMS-1)/2),STAT=IFLAG)
        CALL CHALL('TAUNUL',IFLAG)
        TAUNUL = 0.D00
      ENDIF

c      IF (LASER.OR.PLANCK.GT.1.D-20) THEN
        ALLOCATE(PROBPI(NIMIN:NIMAX,NTRMS,NTRMS),STAT=IFLAG)
          CALL CHALL('PROBPI',IFLAG)
c      ENDIF


      IF(K.EQ.NDT) KIPR = 1
      LOGIPR = ((K-1)/KIPR)*KIPR .NE. K-1
      IF(K.EQ.NDT.AND.IPR.EQ.6) LOGIPR = .FALSE.

************* setting current parameters

c ---- collecting old parameters

      TEVO  = TEV
      BCO   = BC
      BFWO  = BFW
      BPO   = BP
      TEV2O = TEV2
      PT2O  = PT2
      TOLD  = T   ! old time

      SELECT CASE(NDDEP)

        CASE(0)
         TEV  = TEA   +   TEB*T +   TEC*T*T
         ADEN = DENA  +  DENB*T +  DENC*T*T
         EDCN = EDENA + EDENB*T + EDENC*T*T
         TEV2 = TEV2A + TEV2B*T + TEV2C*T*T
         PT2  = PT2A  +  PT2B*T +  PT2C*T*T
         BC   = BCA   +   BCB*T +   BCC*T*T
         BFW  = BFWA  +  BFWB*T +  BFWC*T*T
         BP   = BPA   +   BPB*T +   BPC*T*T

        CASE(1)
         TEV  = TEA+TEB*T+TEC*T*T
         ADEN = DENA/(DENB+DENC*T+DEND*T*T)
         EDCN = EDENA/(EDENB+EDENC*T+EDEND*T*T)
         TEV2 = TEV2A+TEV2B*T+TEV2C*T*T
         PT2  = PT2A+PT2B*T+PT2C*T*T
         BC   = BCA+BCB*T+BCC*T*T
         BFW  = BFWA+BFWB*T+BFWC*T*T
         BP   = BPA+BPB*T+BPC*T*T

        CASE(2:3)
         T    = TIMEDP(K)
         TEV  = TEMPDP(K)
         ADEN = DENIDP(K)*TOT  ! to correctly describe the change in ion density when working with a source
         EDCN = DENEDP(K)
         BC   = CNBEAM(K)
         BFW  = FWBEAM(K)
         BP   = PCBEAM(K)

        CASE(4:5)
         T    = TIMEDP(K)
         TEV  = TEMPDP(K)
         ADEN = DENIDP(K)*TOT  ! to correctly describe the change in ion density when working with a source
         EDCN = DENEDP(K)
         TEV2 = CNBEAM(K)
         PT2  = PCBEAM(K)

      END SELECT

      SELECT CASE(NDDEP)

       CASE(0:1)
        TEND=T+DT

       CASE(2:)
        TEND=TIMEDP(K+1)

      END SELECT


      IF (NDDEP.GE.2) THEN
        IF(RADIDP(K).GT.1D-20) RADIUS = RADIDP(K)  ! do not combine two ifs into one here!!!
      ENDIF 

      IF (BP.GT.1D-15)  PRINT 250, BP,BC,BFW
      IF (BP.LT.-1D-15) PRINT 2500, DABS(BP),BC,BFW
      IF (PT2.GT.1D-15) PRINT 260, PT2,TEV2

250   FORMAT 
     *  (' ******************************************************** ',
     *   /,' *** ',1PE10.3,
     *   ' RECT Beam is ON at ',0P,F7.0,' and FW ',F7.0,/,
     *   ' ******************************************************** ')
2500  FORMAT 
     *  (' ******************************************************** ',
     *   /,' *** ',1PE10.3,
     *   ' GAUSS Beam is ON at ',0P,F7.0,' and FW ',F7.0,/,
     *   ' ******************************************************** ')
260   FORMAT (' *** ',1PE10.3,' 2nd Maxw is ON at ',0P,F7.0)

************* time-dependence

**** check if laser is on ****
      LAS_ON = .FALSE.
      IF (K.EQ.1) LAS_OLD = .FALSE.
      IF (LASER) THEN
        DO K9 = 1, NLASTR
c        print*,told,ALASER(K9,8)
c          IF (T.GE.ALASER(K9,7).AND.TOLD.LE.ALASER(K9,8)*1.01) LAS_ON = .TRUE.
          IF (T.GE.ALASER(K9,7).AND.T.LE.ALASER(K9,8)) LAS_ON = .TRUE.
        ENDDO
        IF (LAS_ON.NEQV.LAS_OLD) THEN
          LAS_CHNG = .TRUE.
        ELSE
          LAS_CHNG = .FALSE.
        ENDIF
        PRINT*,'====== LAS_ON: ',LAS_ON,' | LAS_CHNG: ',LAS_CHNG
        IF (LAS_ON) LASWASON = .TRUE.  ! Laser was turned on at one point!
      ENDIF


**** LOGTDP is true if PLASMA parameters (NOT LASER!!!) change
      LOGTDP=(DABS(TEVO-TEV)).GT.1.D-10.OR.
     *  (DABS(TEV2O-TEV2))   .GT.1.D-10.OR.
     *  (DABS(PT2O-PT2))     .GT.1.D-10.OR.
     *  (DABS(BCO-BC))       .GT.1.D-10.OR.
     *  (DABS(BFWO-BFW))     .GT.1.D-10.OR.
     *  (DABS(BPO-BP))       .GT.1.D-10
c     *   .OR.LAS_ON
     *   .OR.NDEBUG.EQ.3
c     *  LASER
c     *  .OR. NDDEP.GE.2
c     *  BP.GT.1.D-20.OR.
c     *  PT2.GT.1.D-20

      IF (NDEBUG.EQ.7) LOGTDP = .FALSE.

      IF (LOGTDP) PRINT *,'======= '
c      print*,TEV2O,TEV2,TEV2A,TEV2B,TEV2C


c --- random number: 
c --- for steady only on first step
c --- for TD on all steps
      IF (NDEBUG.EQ.4.AND.(LOGTDP.OR.K.EQ.1)) THEN 
        LRAND = .true.
        print*,' ======= Random factor for rates ======='
      ELSE
        LRAND = .false.
      ENDIF

      IF(PT2.LT.0.D0) STOP 'ERROR in QUASI: PT2 < 0'
      LOGBM=DABS(BP).LT.1.D-20
      
      IF (BP.GT.1.D-20) THEN
        BLOW=BC-BFW/2.D0
        BUPP=BC+BFW/2.D0
      ELSEIF (BP.LT.-1.D-20) THEN
        BLOW=BC-BFW*2.5D0
        IF (BLOW.LT.0.D0) BLOW = 0.D0
        BUPP=BC+BFW*2.5D0
        COMCOG1 = 4.D0*ALN2/BFW**2
        COMCOG2 = 2.D0*SQLN2/DSQRT(PI)/BFW
      ENDIF

      TEV32=TEV**1.5D0
      TEV232=TEV2**1.5D0

      TC=TEV            !<--------- current temperature------------------|
      TC32=TEV32        !<--------- and T**1.5 to be used in subroutines-|

      EDEN0=EDEN

c      IF(PT2.LT.1.D-10) THEN
c        TEV2=1.D-1    ! <------- THIS TO AVOID DIVIDE BY ZERO MESSAGE  ---|
c        TEV232=1.D0   !                         WHEN PT2=0     -----------|
c      ENDIF 


*** 
      COMCOE = 5.93D7**2 * 1.9028317D-8 / TC32
      IF (IHEXC.EQ.1) THEN
        COMCHX = 2.D0*DSQRT(2.D0)*
     *            SLIGHT/SQRTPI/DSQRT(HMASS*938.3D6)/TC32
      ENDIF

      CALL DENTEMP(POP,NDIM1,ADEN,CHDEN,EDEN,TEV,EDCN,T,
     *             RADIUS,NEXCL,NDDEP,TEV2,PT2,0)

      EFFION = ADEN
      IF (IABS(NOPAC).EQ.2) EFFION = EDEN/ZMEAN

      IF (EDEN.EQ.0) STOP 'ERROR in QUASI: Electron Density = 0 !!!' 

**** zeroing losses arrays after each step
c      ELOSS  = 0.D0
c      ELOSST = 0.D0
c      ELEVLO = 0.D0
c      RLOSS  = 0.D0
c      RLOSST = 0.D0
c      RRLOST = 0.D0
c      THRTWO = 1.5D0

      IF (BFW .EQ. 0.D0) THEN
        BHT = 1.D0
      ELSE
        BHT = 1.D0/BFW
      ENDIF

      SMX = 10.D0*(ADEN+EDEN)**(-.66666667D0)
      IF (SMX.GT.1.D-07) SMX = 1.D-07

c     SMX=1.D-12                             !  <-   MAX CROSS-SECTION

**** zeroing various arrays ****
      COLEAV = 0.E0
      TOTRAD = 0.E0
c      PROB3B = 0.D0
      PROBRR = 0.D0
      PROBAI = 0.D0
      PROBDC = 0.D0
      PROBI  = 0.D0
c      PROB2I = 0.D0
c      ESCAPE = 1.D0
      A      = 0.D0
      AMAT   = 0.D0


      COF = 1.D0
      IF(K.NE.1) THEN
        COF=EDEN/EDEN0
      ELSE
        PROBEX=0.D0
c        PROBDX=0.D0
        PRAD=0.D0
      ENDIF

*** AGGREGATE LEVELS ***
      IF (NDEBUG.EQ.1) THEN
        WRITE (3,*) 'Before aggregate:'
        DO KY=1,NDIM1
          WRITE (3,*) NM1(KY),NM2(KY),POP(KY),ENRG1(NM1(KY),NM2(KY))
        ENDDO
      ENDIF

*** this block calculates aggr, IP lowering, and ioniz energies for all states

      DO L1=NSPMIN,NELMAX
       LNTRMC(L1)=0
       LGR = NTRM(L1)

       CALL AGGR(NMIN(L1),NMAX(L1),NTRM(L1),PION(L1)
     *          ,EI1(L1),L1,POP,NAGNAG(L1),DEIT(L1),DEB)

       IF(NAGGROUT.EQ.1) RETURN

       CALL TOTDIM(NSPMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT)

       IF (NTRM(L1).NE.LGR) LNTRMC(L1)=1    ! LNTRMC is 1 when number of states changes

      END DO




*** now process rates etc.

      ALLOCATE(BSMP(NSPMIN:(NSPMAX-1),NTRMS,NTRMS,4),STAT=IFLAG)
        CALL CHALL('BSMP',IFLAG)
      ALLOCATE(BSMP0(4),STAT=IFLAG)
        CALL CHALL('BSMP0',IFLAG)

      BSMP0 = 0.E0
      BSMP  = 0.E0
      
      OPEN(37,FILE='bcfp.bin',FORM='UNFORMATTED')
      DO
        READ(37,ERR=2247,END=2248) NRZ,NRL,NRU,(BSMP0(JB4),JB4=1,4)
c        print*,NRZ,NRL,NRU
c --- analyzing all stuff
        IF (NRL.LT.0) NRL = NTRM(NRZ) - NRL
        IF (NRU.LT.0) NRU = NTRM(NRZ+1) - NRU
        DO JB4=1,4
          BSMP(NRZ,NRU,NRL,JB4) = BSMP0(JB4)
        ENDDO

      ENDDO
2248  CLOSE(37)

      DEALLOCATE(BSMP0,STAT=IFLAG)
        CALL CHDALL('BSMP0',IFLAG)

      DO 251 L1=NSPMIN,NELMAX

       DO L2=1,NTOTRM(L1)
         IF (L2.EQ.NTRM(L1).AND.NAGNAG(L1).EQ.1) CYCLE

*** for autoionizing states
         L21 = L2
         IF (L2.GT.NTRM(L1)) L21 = L2 - NTRM(L1) + NNTRMS

         ENRG(L1,L2)  = ENRG0(L1,L21)
         ENRG1(L1,L2) = EI1(L1) - ENRG(L1,L2)
         
         EXTRA(L1,L2)  = EXTRA0(L1,L21)
         IF (NDDEP.GE.2) EXTRA(L1,L2) = EXTRA(L1,L2) * XTR(K)
c      if (EXTRA0(L1,L21).NE.0) print*,L1,L21,L2,EXTRA0(L1,L21)

**** ATTENTION!!!!!!! ****
**** ENRG1 for autoionizating states is calculated with respect to
**** the next ZI excited state

         IF (L2.GT.NTRM(L1)) THEN
c  first check energy
c            ENRG1(L1,L2) = EI1(L1) + ENRG0(L1+1,NNION(L1,L2-NTRM(L1))) 
c     *                   - ENRG(L1,L2)

c IP lowering for AI ignored     
           IF (L1.EQ.NSPMAX) THEN
             ENRG1(L1,L2) = 0.001D0
           ELSE
            ENRG1(L1,L2) = PION(L1) + ENRG0(L1+1,NNION(L1,L21-NNTRMS)) 
     *                   - ENRG(L1,L2)
           ENDIF
            IF (ENRG1(L1,L2) < 0) THEN
c                PRINT '(a,i5,i5,i5,a)','   --- ENRG1 negative for ',L1,
c     *            L2,NTRM(L1)-L2,
c     *          ';   now set to 0.01'
                ENRG1(L1,L2) = 1.D-02
            ENDIF
c  move population from disappearing autoionization state into
c  excited state of the next ion
c           IF (ENRG1(L1,L2) .LT. 0.D0) THEN
c             POP(NMT(L1+1,NNION(L1,L2-NTRM(L1)))) =
c     *         POP(NMT(L1+1,NNION(L1,L2-NTRM(L1)))) + POP(NMT(L1,L2))
c             POP(NMT(L1,L2)) = 0
c           ENDIF
         ENDIF

* here ENRG0 ---- maybe better to use ENRG but... *

c -------------------------------------------------
c -------------------------------------------------
c   here we try to take into account modification
c   of the statistical weight due to IP lowering

         RADORB = BOHR*NI0(L1,L21)**2/L1
         IF (RADORB .GE. DEB) THEN
           DEGMOD =  DEXP(1.D0 - (RADORB/DEB)**0.5)
           DEGMOD = 1.D0
         ELSE
           DEGMOD = 1.D0
         END IF

         DEGN(L1,L2) = DEGN0(L1,L21) * DEGMOD


         KSI(L1,L2)  = KSI0(L1,L21)
         KSIN(L1,L2) = KSIN0(L1,L21)
         NI(L1,L2)   = NI0(L1,L21)
         QNMB(L1,L2) = QNMB0(L1,L21)
         
         IF (IHEXC.EQ.1) THEN
           READ(QNMB(L1,L2),'(5X,A1)') LTEMP
           IF (QNMB(L1,L2)(3:7).EQ.'extra') THEN
             LOPT(L1,L2) = -1
           ELSE
             LOPT(L1,L2) = LANG(LTEMP)
           ENDIF
         ENDIF
         
       ENDDO
251   CONTINUE

**** debug ****
      IF (NDEBUG.EQ.1) THEN
        WRITE (3,*) 'After aggregate:'
        DO KY=1,NDIM1
          WRITE (3,*) NM1(KY),NM2(KY),POP(KY),ENRG1(NM1(KY),NM2(KY))
        ENDDO
      ENDIF
**** enddebug ****



      CALL TOTDIM(NSPMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT)
      IF (NSPMAX.EQ.NUCCH+1) THEN
        DEGN(NUCCH+1,1)=1.D0
        ENRG1(NUCCH+1,1)=ENRG(NUCCH+1,1)
      ENDIF

      PRINT 259, NDIM1
      WRITE (12,258) T,NDIM1

259   FORMAT ('+++++ CURRENT Total Number of States =',I6)
258   FORMAT (/,'Time =',1PE15.8,
     *        ' +++++ CURRENT Total Number of States =',I6,/)

*** setting dimensions for working array
      NWORK=12*NDIM1+NDIM1**2+50

*** printout of cross sections (rates for DR) ***
c      IF(NCROSS.EQ.1.AND.K.EQ.1) CALL CSOUT(NAGNAG,CIAG)
      IF(NCROSS.EQ.1.AND.K.EQ.1) print*,'No more printout for you......'

      IF (IFBSPR.GE.1 .AND. K.EQ.1) THEN
        DFBENR = (FBEUPP - FBELOW)/IFBPNT

c --- allocate free-bound spectrum array

        ALLOCATE (FBSPCT(0:IFBPNT),STAT=IFLAG) 
        CALL CHALL('FBSPCT',IFLAG)
        FBSPCT = 0.D0

        ALLOCATE (FBZ(NDIM,0:IFBPNT),STAT=IFLAG) 
        CALL CHALL('FBZ',IFLAG)
        FBZ = 0.D0

      ENDIF

*----------------------------------------------
*             START RATE CALCULATIONS         *

********************************************************************
*   probabilities of collisional ionization (ZI,IL) -> (ZI+1,IU)   *
*   and 3-body recombination  -- inverse                                     *
********************************************************************

        CALL DO_TIME(' !!! RATES',0)
        PRINT '(A)',' ------------'
        PRINT '(A,$)',' !!! Ionization/3-Body...'


      ALLOCATE(PROB3B(NIMIN:NIMAX,NTRMS,NTRMS),STAT=IFLAG)
        CALL CHALL('PROB3B',IFLAG)
      PROB3B = 0.D0
      PROBPI = 0.D0

      DO ZI = NSPMIN,NSPMAX-1
        IF (IREC.EQ.10) EXIT
        IF (ZI.EQ.NELMAX.AND.LOGELM) EXIT
        
       DO IL = 1,NTOTRM(ZI)
          IF (IREC.EQ.12.AND.IL.GT.1) EXIT   ! <--- exclude ionization 
                                     ! <--- FROM excited states

          IF (NDEBUG.EQ.-3.AND.IL.GT.NTRM(ZI)) EXIT   ! <----- exclude ionization from autoionizing states                                   

          DO IU = 1,NTOTRM(ZI+1)  ! <-------- IMPORTANT POINT !!!!!!!!!!!!
            IF (IREC.EQ.13.AND.IU.GT.1) EXIT   ! <--- exclude ionization 
                                          ! <--- INTO excited states
            IF (IREC.EQ.11.AND.BSMP(ZI,IU,IL,1).LT.0.D0) CYCLE

            IF (ABS(BSMP(ZI,IU,IL,2)).LT.1.D-30) THEN ! ionization fit coefficients

              AA=A1(ZI)
              BB=B1(ZI)
              CC=C1(ZI)

            ELSE

              AA = 0.D0
              BB = 0.D0
              CC = 0.D0

              AA=BSMP(ZI,IU,IL,2)
              BB=BSMP(ZI,IU,IL,3)
              CC=BSMP(ZI,IU,IL,4)

            ENDIF

            BS = ABS(BSMP(ZI,IU,IL,1))
c      print*,zi,iu,il,bs,aa,bb,cc
            IF (BS.GT.1.D4.AND.DABS(AA)+DABS(BB)+DABS(CC).LT.1.D-20) 
     *          CYCLE         ! autoionization rate 
            IF (BS.LT.1.D-09.AND.IL.NE.NTRM(ZI)) CYCLE
            IF (IL.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1.AND.IU.GE.2) CYCLE ! aggregate - only into the ground state

            UIL = ENRG1(ZI,IL) + ENRG(ZI+1,IU)   ! ionization energy

            IF (IL.GT.NTRM(ZI)) THEN
              UIL = ENRG1(ZI,1) + ENRG(ZI+1,IU) - ENRG(ZI,IL)
c        print*,'a',zi,il,iu
**** exclude autoionization states above the ionization potential
**** problem: population disappear
              IF (ENRG1(ZI,IL).LT.0D0.OR.ENRG1(ZI+1,IU).LT.0D0) THEN
c            IF (UIL.LT.DEIT(ZI).AND.IL.GT.NTRM(ZI)) THEN
c              print '(a,i3,a,i3.3)','autoion LEVEL disapp: ',ZI,'/',IL
                PROBI(ZI,IU,IL)  = 0.D0
                PROBPI(ZI,IU,IL) = 0.D0
                PROB3B(ZI,IU,IL) = 0.D0
                CYCLE
              ENDIF
            ENDIF
c      print*,zi,iu,il,uil,bs,aa,bb,cc

**** remove UIL <= 0 if accidentally
            IF (UIL.LE.0.D0) CYCLE

**** scaling or calculated cross sections

c            print '(3i6,3X,F10.4,3X,4E13.5)',ZI,IL,IU,UIL,BS,AA,BB,CC

            KS = KSI(ZI,IL)
            IF (BSMP(ZI,IU,IL,1) .LT. 0.D0) KS = KSIN(ZI,IL)

**** ionization coefs from aggregate
            IF (IL.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) THEN

              KS = 1
              BS = 1
              IF (IREC.EQ.10) CYCLE

            ENDIF

c FAC-calculated cross sections have AA < 0
            IF (AA.LT.0.D0) THEN
              KS = 1
              BS = BSMP(ZI,IU,IL,1)
            ENDIF
          
            CI3BI = 6.51D-14/UIL/UIL*AA*KS*BS
            CI3BR = UIL*DEGN(ZI,IL)*EDEN/DEGN(ZI+1,IU)*1.655D-22/TC32

c        print*,'b',zi,il,iu,aa,ks,bs
            IFAIL = 1
            IX=0
            PROBI(ZI,IU,IL) = EDEN*RATES(UIL,UPPLIM(UIL,TEV),
     *        'IONIZ','SVFI3B',LOGBM)
c        print*,'c',zi,il,iu,PROBI(ZI,IU,IL)

c        if (il.eq.1229.or.iu.eq.1229.and.probi(ZI,IU,IL).ne.0.d0)
c     *    print*,il,iu,probi(ZI,IU,IL)
     
     
**** addition due to proton-impact ionization and charge-exchange 

            IF (IHEXC.EQ.1.AND.ZI.EQ.1.AND.NUCCH.EQ.1) THEN
              SIGV = 0.D0
              SIGCXV = 0.D0
              PVELOC = DSQRT(2.D0*EHEAVY/9.38D8)*SLIGHT
c              READ(QNMB(ZI,IL),'(4X,I1)') NTEMP
              
              CALL SIGHEA(SIGV,SIGCXV,NTEMP,EHEAVY)
c              print*,zi,il,ntemp,sigv,VPROT(TC,1.5D0),TC
c              SIGV = SIGV*VPROT(TC,1.5D0)
c              if (K.EQ.1) print*,'  a  ',SIGV,SIGCXV
              SIGV = SIGV * PVELOC
              SIGCXV = SIGCXV * PVELOC
              

              PROBI(ZI,IU,IL) = PROBI(ZI,IU,IL) + 
     *          EDEN*SIGV + EDEN*SIGCXV
            
            ENDIF

**** addition due to CX (effective ionization) ****

            IF (NDEBUG.EQ.2.AND.IU.EQ.1) THEN
              DO KF = 1,NEXTRN
                IF (EXTINP(KF,1).EQ.0) EXIT
                IF (EXTINP(KF,1).NE.ZI.OR.EXTINP(KF,2).NE.IL) CYCLE
                PROBI(ZI,IU,IL) = PROBI(ZI,IU,IL) + EXTINP(KF,5)*
     *            POP(NMT(NINT(EXTINP(KF,3)),NINT(EXTINP(KF,4))))*ADEN
              ENDDO
            ENDIF

            IF (LRAND) RANI3B = RANDFU(RARA,ZI)
            
            IF (LRAND) PROBI(ZI,IU,IL) = PROBI(ZI,IU,IL) * RANI3B


            COLEAV(NMT(ZI,IL)) = COLEAV(NMT(ZI,IL)) + PROBI(ZI,IU,IL)

****  3-Body Recombination  ****
            IF (IREC.EQ.2.OR.IREC.EQ.4.OR.IREC.EQ.6.OR.IREC.EQ.10)
     *        GOTO 32
            XLIM1 = 0.01D0
            IX = 1
            PROB3B(ZI,IU,IL)=EDEN*RATES(XLIM1,UPPLIM(UIL,TEV)*2
     *       ,'3B-RECOMB','SVFI3B',LOGBM)

            IF (LRAND) PROB3B(ZI,IU,IL) = PROB3B(ZI,IU,IL) * RANI3B

! determining the closest ion/rec level to keep width reasonable

			IF (IU.EQ.1) THEN
				IF (UIL*EVTOHZ.LT.ENEAR(ZI+1,1)) ENEAR(ZI+1,1) = UIL*EVTOHZ
				IF (UIL*EVTOHZ.LT.ENEAR(ZI,IL))  ENEAR(ZI,IL)  = UIL*EVTOHZ
			ENDIF

            COLEAV(NMT(ZI+1,IU)) = 
     *            COLEAV(NMT(ZI+1,IU)) + PROB3B(ZI,IU,IL)
          ENDDO
32        CONTINUE        

****  Double-electron Ionization  ****

*******************************************************
**** ATTENTION   ATTENTION   ATTENTION  ***************
**** multiple ionization is KILLED FOREVER!!!  ********
*******************************************************

          CYCLE ! --------- <<<<<<<<<<<<<<<<<

          IF (IREC.EQ.8.OR.IREC.EQ.10.OR.IREC.EQ.11.OR.ZI+2.GT.NSPMAX)
     *      CYCLE

          IF (IL.NE.1) CYCLE                ! no double ionization into excited states

          DELE = ENRG1(ZI,1)+ENRG1(ZI+1,1)      ! Double ionization CSs are!
          CONSTMI = 2.07D-17*RY*RY/DELE/DELE    ! determined according to  !
          IF (KSI(ZI,1).GE.2) THEN              ! our formula ONLY!      !
            KSMI=KSI(ZI,1)*(KSI(ZI,1)-1)/2      !!!!!!!!!!!!!!!!!!!!!!!!!!!!
          ELSE
            KSMI=KSIN(ZI,1)
          ENDIF

          CONSTMI = CONSTMI*KSMI
c          PROB2I(ZI,IL) = EDEN*RATES(DELE,UPPLIM(DELE,TEV),
c     *                           'DBL-IONIZ','SVFMI',LOGBM)
****  Multi-electron Ionization (triple, quadruple, etc) ****
****
****  Here Some Coefficients May Be Dependent On The Ions Involved ****
c830       IF (IREC.EQ.9.OR.IREC.EQ.10.OR.IREC.EQ.11.OR.ZI+3.GT.NSPMAX)
c     *      CYCLE
c
c          DO KMI=ZI+3,NSPMAX
c                DELE=DELE+ENRG1(KMI-1,1)
c                MMI=KMI-ZI         !<--------- ionization degree
c                NELECT=NUCCH-ZI+1  !<--------- total number of electrons
c                KSIS=2
c                IF (NELECT.LE.2) KSIS=0
c                KSIK=NELECT-KSIS
c
c                IF (MMI.LE.KSIK) THEN
c                  IZMI=FCTRL(KSIK)/FCTRL(MMI)/FCTRL(KSIK-MMI)
c                ELSE
c                  IZMI=FCTRL(KSIS)/FCTRL(MMI-KSIK)/FCTRL(KSIS-MMI+KSIK)
c                ENDIF
c
c                CONSTMI=3.52D-16/17.d0**(MMI-1.D0)*RY*RY/DELE/DELE*IZMI
c                PROBMI(ZI,KMI) = EDEN*RATES(DELE,UPPLIM(DELE,TEV),
c     *                             'MLT-IONIZ','SVFMI',LOGBM)
c          ENDDO
        ENDDO
      ENDDO    !------------------------------------------------------|

****************************************************************
**** PROBABILITY OF AUTOIONIZATION AND DIELECTRONIC CAPTURE ****
****************************************************************

      INQUIRE(FILE='ms.inp',EXIST=FILEEX)
      IF(FILEEX) THEN
        OPEN(37,FILE='ms.inp')
        PRINT '(A)',' ===> Using file ms.inp for DC/AI modifications <==='
        ALLOCATE(DRMS(NSPMIN:NSPMAX,NTRMS))
        CALL CHALL('DRMS',IFLAG)
        DRMS = 1.0
        DO
          READ(37,*,END=5575,ERR=2237) INI,IIL,TMP
          IF (INI.LT.NSPMIN.OR.INI.GT.NSPMAX) CYCLE
          DRMS(INI,IIL) = TMP
        ENDDO
      ENDIF

5575  CLOSE (37)

      INQUIRE(FILE='dc_aim_sc.inp',EXIST=FILEEX)
      IF(FILEEX) THEN
        OPEN(37,FILE='dc_aim_sc.inp')
        READ(37,*) IZI
        IF (IZI.LT.NSPMIN.OR.IZI.GT.NSPMAX-1) STOP 'Wrong Z in dc_aim_sc.inp'
        ALLOCATE(DCAIM(IZI:IZI,NTOTRM(IZI+1),(NTRM(IZI)+1):NTOTRM(IZI)),STAT=IFLAG)
        CALL CHALL('DCAIM',IFLAG)
        DCAIM = 1.0
        DO
          READ(37,*,END=5574) INI2,INI3,DC1
          DCAIM(IZI,INI3,NTRM(IZI)-INI2) = DC1
        ENDDO
      ENDIF

5574  CLOSE (37)

      IF (IREC.EQ.3.OR.IREC.EQ.5.OR.IREC.EQ.6.OR.IREC.EQ.7.OR.IREC.EQ.10) GOTO 5576


      CALL DO_TIME('',0)
      PRINT '(A,$)',' !!! Autoionization/Dielectronic capture...'


      DO ZI = NSPMIN,NSPMAX-1
        IF (NATRM(ZI).EQ.0) CYCLE
        DO IL = NTRM(ZI)+1,NTOTRM(ZI)
          DO IU = 1,NTOTRM(ZI+1)
c      print*,zi,il,iu,BSMP(ZI,IU,IL,1)
            IF (BSMP(ZI,IU,IL,2) .NE. 0.D0. OR .
     *          BSMP(ZI,IU,IL,3) .NE. 0.D0. OR .
     *          BSMP(ZI,IU,IL,4) .NE. 0.D0. OR .
     *          ABS(BSMP(ZI,IU,IL,1)) .LT. 1.D-20) CYCLE

c        if(zi.eq.49.and.il.eq.1134) print *,IU,BSMP(ZI,IU,IL,1)
              PROBDC(ZI,IU,IL-NTRM(ZI)) = DICAPT(ZI,IU,IL,BSMP(ZI,IU,IL,1))*EDEN
              PROBAI(ZI,IU,IL-NTRM(ZI)) = BSMP(ZI,IU,IL,1)
              IF(ALLOCATED(DRMS)) THEN
                PROBDC(ZI,IU,IL-NTRM(ZI)) = PROBDC(ZI,IU,IL-NTRM(ZI))*DRMS(ZI,IL)
                PROBAI(ZI,IU,IL-NTRM(ZI)) = PROBAI(ZI,IU,IL-NTRM(ZI))*DRMS(ZI,IL)
              ELSE IF(ALLOCATED(DCAIM)) THEN
                PROBDC(ZI,IU,IL-NTRM(ZI)) = PROBDC(ZI,IU,IL-NTRM(ZI))*DCAIM(ZI,IU,IL)/BSMP(ZI,IU,IL,1)
              ENDIF

*********************************************************
**** Rates EXTRA(ZI,IL) for AI levels simulate, e.g., cascades
*********************************************************


            IF (EXTRA(ZI,IL) .GT. 1D-20) THEN
              PROBDC(ZI,IU,IL-NTRM(ZI)) = PROBDC(ZI,IU,IL-NTRM(ZI)) + EXTRA(ZI,IL)
c              PRINT *,'Added for AI: ',ZI,IU,IL
            ENDIF
          ENDDO
        ENDDO
      ENDDO

5576  CONTINUE

      DEALLOCATE(BSMP,STAT=IFLAG)
        CALL CHDALL('BSMP',IFLAG)

      IF (ALLOCATED(DRMS))  THEN 
        DEALLOCATE(DRMS)
        CALL CHDALL('DRMS',IFLAG)
      ENDIF
      IF (ALLOCATED(DCAIM)) THEN
        DEALLOCATE(DCAIM,STAT=IFLAG)
        CALL CHDALL('DCAIM',IFLAG)
      ENDIF

      CALL DO_TIME('',0)

*^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

***********************************************************************
**** RADIATIVE RECOMBINATION TO ALL non-autoionizing states OF     ****
**** ION WITH Z-1 from ground state of Z                           ****
**** and Charge Exchange
***********************************************************************

      PRINT '(A,$)',' !!! Radiative Recombination...'


*** preparing arrays for radrec


      ALLOCATE(RR(NSPMIN:(NSPMAX-1),NTRMS,NTRMS,5),STAT=IFLAG)
        CALL CHALL('RR',IFLAG)

      ALLOCATE(RR0(5),STAT=IFLAG)
        CALL CHALL('RR0',IFLAG)

      RR0 = 0.D0
      RR  = 0.D0
      
      OPEN(38,FILE='rrec.bin',FORM='UNFORMATTED')
      DO
        READ(38,ERR=2251,END=2250) NRZ,NRL,NRU,(RR0(JA),JA=1,5)
        
        IF (NRL.LT.0) NRL = NTRM(NRZ) - NRL
        IF (NRU.LT.0) NRU = NTRM(NRZ+1) - NRU
        DO JA=1,5
          RR(NRZ,NRU,NRL,JA) = RR0(JA)
        ENDDO
      ENDDO
      
2250  CLOSE(38)

      DEALLOCATE(RR0,STAT=IFLAG)
        CALL CHDALL('RR0',IFLAG)



 237  CONTINUE
      XLIM1 = 0.01D0


c      IU=1

      DO ZI = NSPMIN,NSPMAX-1
       IF (ZI.EQ.NELMAX.AND.LOGELM) EXIT
       DO IL = 1,NTOTRM(ZI)
        DO IU = 1,NTOTRM(ZI+1)

c        if(zi.eq.4.and.iu.eq.4) print*,'a1'

        IF (IREC.EQ.1.OR.IREC.EQ.4.OR.IREC.EQ.5.
     *    OR.IREC.EQ.7.OR.IREC.EQ.10) GOTO 2111
c        if(IL.eq.1.and.iu.lt.6) print*,ZI,IU,IL,RR(ZI,IU,IL,1),RR(ZI,IU,IL,2)

c          BS = DABS(BSMP(ZI,IU,IL,1))
c photoionization energy
          EI = ENRG1(ZI,IL)+ENRG(ZI+1,IU)
          IF (EI.LE.0D0) CYCLE
          IF (ZI.EQ.NUCCH) GOTO 1143

c        if(zi.eq.4.and.iu.eq.4) print*,'a2'
** Kramers rate into all levels (up to infinity) included into aggregate
** from Shevelko & Pal'chikov, p.126
** only from the true ground state

1145      IF (IL.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) THEN
            IF (IU.GT.1) CYCLE
            BT1 = ZI*ZI*RY/NMIN(ZI)/NMIN(ZI)/TEV
            EEI = DLOG(1.+(.562+1.4*BT1)/BT1/(1.+1.4*BT1))
            SM  = (DLOG(1.78*BT1)+EEI*(1.+BT1/NMIN(ZI)))*ZI*DSQRT(BT1)
            PROBRR(ZI,1,NTRM(ZI)) = SM*2.60D-14*NMIN(ZI)*EDEN*LAGGR(ZI)
            PROBRR(ZI,1,NTRM(ZI)) = PROBRR(ZI,1,NTRM(ZI))*(1.D0-BP1)
            CYCLE
          ENDIF  

c        if(zi.eq.4.and.iu.eq.4) print*,'a3',zi,iu,il,RR(ZI,IU,IL,1)
          IF (ABS(RR(ZI,IU,IL,1)).LT.1.D-30
     *           .AND.(.NOT.(IL.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1))) 
     *      GOTO 2233

c        if(zi.eq.4.and.iu.eq.4) print*,'a3a'
** Kramers rate into high-n H-like states from Shevelko & Pal'chikov, p.126
** THIS DOES NOT WORK WELL FOR EBITS!!!!
          IF (RR(ZI,IU,IL,1).EQ.-1.D0) THEN
            BETA = EI/TEV
            EEI = DLOG(1.+(.562+1.4*BETA)/BETA/(1.+1.4*BETA))
            PROBRR(ZI,1,IL) = 5.20D-14*ZI*BETA**1.5D0*EEI*EDEN*LAGGR(ZI)
** free-bound continuum
            IF (IFBSPR.NE.1.OR.K.NE.NDT) CYCLE
          ENDIF

1143      DO KX=1,5
            RXX(KX)=RR(ZI,IU,IL,KX)
          ENDDO

c          GOTO 1144
          IF (IL.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) GOTO 1145

c        if(zi.eq.4.and.iu.eq.4) print*,'a4'
          NHYD = NI(ZI,IL)
          IF (QNMB(ZI,IL)(3:7)  .EQ. 'extra') THEN  ! high-n Rydberg states
            RXX(1) = -1.D0
          ELSE IF (ZI.EQ.NUCCH.AND.QNMB(ZI,IL)(9:10) .EQ. 'n=') THEN! n hydrogenic states
            RXX(1) = 3.D0
          ELSE IF (ZI.EQ.NUCCH.AND.LRRRJ) THEN
            LHYD = LANG(QNMB(ZI,IL)(6:6))    ! nl hydrogenic states
            RXX(1) = 5.D0
            
          ENDIF
          
**** calculation of the RR continuum spectrum ****

1144      IF (IFBSPR.GE.1 
     *     .AND.
     *     (IFBSPR.EQ.99 .OR. K.EQ.NDT .OR.
     *     (IFBSPR.GE.2.AND.K.EQ.(K/IFBSPR)*IFBSPR))
     *     ) THEN

c		    IF (BP.EQ.-1) IBP=2

c ----------- INCORRECT! fix ibp etc!!!!

            IF (DABS(BP).EQ.1.D0) THEN
              IBP = 2
            ELSE
              IBP = 0
            ENDIF

            DO KFB = 0,IFBPNT
              FBENRG = FBELOW + DFBENR*KFB
              IF (EI.GT.FBENRG) CYCLE
              TMP1 = 1.602D-19 * EDEN * FBENRG * SVFRR(FBENRG-EI) ! J/s/cm3/eV
              FBZ(NMT(ZI+1,IU),KFB) = FBZ(NMT(ZI+1,IU),KFB) + TMP1
            ENDDO
          
          ENDIF

**** photorecombination rate
          IF (RXX(1).NE.0.) THEN
            PROBRR(ZI,IU,IL) = EDEN*RATES(XLIM1,UPPLIM(EI,TEV)*2,
     *       'RAD-REC','SVFRR',LOGBM) 
          ELSE
            PROBRR(ZI,IU,IL) = 0.D0
          ENDIF

          IF (LRAND) PROBRR(ZI,IU,IL)=PROBRR(ZI,IU,IL)*RANDFU(RARA,ZI)

**** photoionization if a laser is present 
c        print*,ZI,IL,ALASINT,FRQNCY,FRQNCY*HPLNCK/1.602D-12,EI
          IF (LASER.AND.LAS_ON) THEN
            DO KLA=1,NLASTR

              IF (T.LT.ALASER(KLA,7)) CYCLE          ! time is smaller
              IF (NINT(DABS(ALASER(KLA,0))).EQ.1) THEN            ! Rectangle
                IF (T.GT.ALASER(KLA,8)) CYCLE        ! time is longer 
                ALASINT = ALASER(KLA,4)
              ELSE IF (NINT(DABS(ALASER(KLA,0))).EQ.2) THEN        ! Gaussian
                ALASINT = 4.D0*ALASER(KLA,4)*
     *                  (1-DEXP(-2.D0*(T-ALASER(KLA,7))/ALASER(KLA,8)))*
     *                  DEXP(-2.D0*(T-ALASER(KLA,7))/ALASER(KLA,8))
              ENDIF

              FRQNCY = SLIGHT*1d8/ALASER(KLA,5)
              ENLAS = FRQNCY*HPLNCK/1.602D-12

c             print*,'d',zi,il,iu,alasint,enlas,ei
              IF (ALASINT.GT.1.D-10.AND.ENLAS.GT.EI) THEN
c            print *,((JK,ALASER(KLA,JK)),JK=0,8)

c            print*,t,ALASER(KLA,7),ALASER(KLA,0),ALASER(KLA,8)
                IF (T.LT.ALASER(KLA,7)) GOTO 2233
                IF (NINT(DABS(ALASER(KLA,0))).EQ.1.AND.T.GT.ALASER(KLA,8)) 
     *             GOTO 2233
                IX = -1    ! make SVFRR photoionization
                PROBPI(ZI,IU,IL) = ALASINT*SVFRR(ENLAS-EI)/FRQNCY/HPLNCK     ! here SVFRR is PHOTOIONIZATION cross section
                IX = 0   ! return SVFRR to photorecombination
              ENDIF
            ENDDO
          ENDIF


*********************************************************
**** Rates EXTRA(ZI,IL) simulate, e.g., charge exchange
**** and (ZI+1,1) --->>> (ZI,IL)
*********************************************************
c        print*,PROBRR(ZI,IU,IL),EXTRA(ZI,IL)
2111      CONTINUE

c  here EXTRA only starts in the next GROUND STATE!!!
          IF (IU.EQ.1.AND.EXTRA(ZI,IL).GT.1.D-50) 
     *         PROBRR(ZI,IU,IL) = PROBRR(ZI,IU,IL) + EXTRA(ZI,IL)

2233      IF (NDEBUG.EQ.2) THEN
            DO KF = 1,NEXTRN
              IF (EXTINP(KF,1).EQ.0) EXIT
              IF (EXTINP(KF,3).NE.ZI .OR. EXTINP(KF,4).NE.IL) CYCLE
              PROBRR(ZI,IU,IL) = PROBRR(ZI,IU,IL) + EXTINP(KF,5)*
     *          POP(NMT(NINT(EXTINP(KF,1)),NINT(EXTINP(KF,2))))*ADEN
            ENDDO
          ENDIF


        ENDDO
       ENDDO
       
**** save for CORONA
       PICOR(ZI) = PROBI(ZI,1,1)       
       
      ENDDO
**** remove leftovers from laser
      ALASINT = 0.D0
      LAS_OLD = LAS_ON

      DEALLOCATE(RR,STAT=IFLAG)
        CALL CHDALL('RR',IFLAG)

      CALL DO_TIME('',0)

*^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
      PRINT '(A,$)',' !!! Radiative/(De)Excitation...'

*** preparing arrays for exc/dexc/rad


      ALLOCATE(CI(NIMIN:NIMAX,NTRMS*(NTRMS-1)/2),STAT=IFLAG)
        CALL CHALL('CI',IFLAG)
      CI = 0.D0

      ALLOCATE(XCF(NIMIN:NIMAX,NTRMS*(NTRMS-1)/2,7),STAT=IFLAG)
        CALL CHALL('XCF',IFLAG)
      XCF = 0.D0

      ALLOCATE(XCF0(8),STAT=IFLAG)
        CALL CHALL('XCF0',IFLAG)
      XCF0 = 0.D0
      
      INQUIRE(FILE='excit.bin',size=NNY)
      IF (NNY.NE.0) THEN
        OPEN(36,FILE='excit.bin',FORM='UNFORMATTED')
        DO
          READ(36,END=2246,ERR=2245) NRZ,NRL,NRU,(XCF0(JA),JA=1,8)
          
          IF (NRL.LT.0) NRL = NTRM(NRZ) - NRL
          IF (NRU.LT.0) NRU = NTRM(NRZ) - NRU
          CI(NRZ,NIDX(NTRMS,NRU,NRL)) = XCF0(8)
          DO NXC=1,7
            XCF(NRZ,NIDX(NTRMS,NRU,NRL),NXC)=XCF0(NXC)
          ENDDO
          
        ENDDO
      ENDIF
      
2246  CLOSE(36)

      IF(IHEXC.EQ.1) THEN
        INQUIRE (FILE='excih.bin',EXIST=FILEEX)
        IF (FILEEX) THEN
          ALLOCATE(EXCIH(NIMIN:NIMAX,NTRMS,NTRMS,5),STAT=IFLAG)
          CALL CHALL('EXCIH',IFLAG)
          
          OPEN(39,FILE='excih.bin',FORM='UNFORMATTED')
          DO
            READ(39,END=2252) N1,N2,N3,(EXCIH(N1,N3,N2,J),J=1,5)
          ENDDO
2252      CONTINUE
        ENDIF
      ENDIF

      DEALLOCATE(XCF0)
        CALL CHDALL('XCF0',IFLAG)

*^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

*****************************************************************
***   PROBABILITIES OF RADIATIVE AND COLLISIONAL TRANSITIONS ****
***   (Z,IL)  <---->  (Z,IU)                                 ****
***   IL IS USED TO DENOTE LOWER LEVEL,                      ****
***   IU IS USED TO DENOTE UPPER LEVEL                       ****
***   PRAD(*,*), PROBEX(*,*), PROBDX(*,*)                    ****
*****************************************************************


c      LOGIC=(.NOT.LASER).AND.(K.GT.1).AND.(PLANCK.LT.1D-20)
            
            
*** start of collisions + radiative

201   FORMAT(A6,(BZ,F6.0),A1,ES10.4,A4)
      

      DO ZI=NSPMIN,NELMAX

c --- rescaling rates by electron density ratio
          LRESCL = (.NOT.LOGTDP)           ! PLASMA TEMPERATURE parameters (Te, beam, T2) do not change
     *             .AND.K.GT.1             ! starting from second step
     *             .AND.LNTRMC(ZI).EQ.0    ! number of states does not change for this ion
     *             .AND.(.NOT.LAS_CHNG)      ! no laser pumping
     *             .AND.PLANCK.LT.1D-20    ! no Planck field
c     *             .AND. IU.NE.NTRM0(ZI)   ! no the highest level ???
     *             .AND. (.NOT. LRAND)     ! no random

          IF(LRESCL.AND.(LAS_ON.AND.DABS(COF-1.D0).GT.1.D-14)) LRESCL = .FALSE. ! density changes when laser is on, then no rescale

c      IF (K.GT.1) THEN
c        PRINT*,LOGTDP,LNTRMC(ZI),LAS_CHNG,PLANCK,LRAND
c        PRINT*,' ======= LRESCL: ',LRESCL,' for ZI =',ZI
c      ENDIF

**** while TOTAL ION population is very small, ignore changes
**** in excitation rates (just for speed)
       IF (K.GE.2.AND.DABS(POPT(ZI)).LT.1D-25) CYCLE

       IF (NTRM0(ZI).EQ.1.AND.NATRM(ZI).EQ.0) CYCLE

       DO IL=1,NTOTRM(ZI)-1
         DO IU=IL+1,NTOTRM(ZI)

           IF (IL.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) THEN
             PROBEX(ZI,IL,IU) = 0.D0
             PROBEX(ZI,IU,IL) = 0.D0
             PRAD(ZI,NIDX(NTRMS,IU,IL)) = 0.D0
             CYCLE
           ENDIF


c           IF (LOGTDP.OR.K.EQ.1.OR.LNTRMC(ZI).EQ.1) GOTO 42
**** rescaling (de)ex of non-aggr for constant temperature ****
           IF (LRESCL) THEN
             PROBEX(ZI,IL,IU) = PROBEX(ZI,IL,IU) * COF
             PROBEX(ZI,IU,IL) = PROBEX(ZI,IU,IL) * COF
           ENDIF

C  AGGR. STATE HAS DIP.-ALLOWED TRANS. TO  EACH STATE J OF THE SAME Z

**** fix high-n H-like levels cross sections pars at the very first step ****
42         DO KX = 1,6
             EXCF(KX) = XCF(ZI,NIDX(NTRMS,IU,IL),KX)
           ENDDO

c           NXN = ININT(XCF(ZI,IU,IL,7))
            NXN = XCF(ZI,NIDX(NTRMS,IU,IL),7)+0.1
 
           DELE = DABS (ENRG(ZI,IU) - ENRG(ZI,IL))! <--- current energy difference

           CIC = CI(ZI,NIDX(NTRMS,IU,IL)) ! <--- current oscillator strength
           IF (IL.EQ.1) CIBM(ZI,IU) = CI(ZI,NIDX(NTRMS,IU,IL))
 
           IF(IU.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) THEN
             CIC = CIAG(ZI,IL)
             NXN = -1                                       !<---  van Regemorter
             IF(IREC.EQ.10) CIC = 0.D0
           ENDIF
 
           IF (LRESCL) GOTO 1440

* ----- no transition
          IF (NXN.EQ.-5) GOTO 1441
          IF (NXN.EQ.0.AND.CIC.EQ.0.D0.AND.IHEXC.EQ.0) GOTO 1440

*** ---------------------------------------------------- ***
******  PROBABILITY OF DEEXCITATION   PROBEX (ZI,IL,IU) ******

*** difference between exc and dexc in order of indices: exc(zi,iu,il) dxc(zi,il,iu)


           IX = 1                                    !<----  deexcitation

           CEXREG = 2.36D-13*DABS(CIC)/DELE/DELE     !VRegemorter

           IF (IREC.EQ.15) THEN
             PROBEX(ZI,IL,IU) = 0.D0
           ELSE
             PROBEX(ZI,IL,IU) = EDEN*RATES(0.d0,UPPLIM(DELE,TEV),
     *        'DE-EXCIT','SVFX',LOGBM)
     
c ---------- adding protons w/ vReg for tokamaks!
             IF (NDEBUG.EQ.8.AND.CIC.LT.0.D0) THEN
               TMPMCF = 0D0
               IF (VPART(TC,1d0,PMASS).GE.VPART(DELE,1d0,PMASS).AND.VPART(TC,1d0,PMASS).LT.VPART(TC,1d0,EMASS)*SQRENA) THEN
                 TMPMCF =
     *              EDEN * VPART(TC,1d0,PMASS) * 4.09D-13 * DABS(CIC) / DELE *  
     *              ((VPART(TC,1d0,PMASS)-VPART(DELE,1d0,PMASS))/(VPART(TC,1d0,EMASS)*SQRENA-VPART(DELE,1d0,PMASS))) /
     *              ENAT / DELE *
     *              DEGN(ZI,IL)/DEGN(ZI,IU) *DEXP(DELE/TC)
               ELSE IF (VPART(TC,1d0,PMASS).GE.VPART(TC,1d0,EMASS)*SQRENA) THEN
                 TMPMCF = 
     *              EDEN * VPART(TC,1d0,PMASS) * 4.09D-13 * DABS(CIC) / DELE * 
     *              (PMASS/2.D0/EMASS/TC) * DLOG(EMASS/PMASS*TC/DELE) *
     *              DEGN(ZI,IL)/DEGN(ZI,IU) *DEXP(DELE/TC)
               ENDIF
               PROBEX(ZI,IL,IU) = PROBEX(ZI,IL,IU) + TMPMCF
             ENDIF

     
           END IF

*** ---------------------------------------------------- ***
***                 proton deexcitations                 ***
*** ---------------------------------------------------- ***

           PRBHDX = 0.D0
c --- first calculate eikonal excitations (Aug 2009) ---
           IF (IHEXC.EQ.1) THEN
             IF (ALLOCATED(EXCIH).AND.ABS(EXCIH(ZI,IU,IL,1)) .GT. 1.E-20) THEN
             
c             PRBHDX = EDEN * SIGEIK(ZI,IU,IL,TC) * VPROT(TC,1.5D0)
             PRBHDX = EDEN * 
     *                  SIGEIK(ZI,IU,IL,EHEAVY,EXCIH(ZI,IU,IL,1),EXCIH(ZI,IU,IL,1),
     *                         EXCIH(ZI,IU,IL,1),EXCIH(ZI,IU,IL,1),EXCIH(ZI,IU,IL,1)) * 
     *                  DSQRT(2.D0*EHEAVY/9.38D8)*SLIGHT
             PRBHDX = PRBHDX * DEGN(ZI,IL)/DEGN(ZI,IU)
             PROBEX(ZI,IL,IU) = PROBEX(ZI,IL,IU) + PRBHDX

             ELSE IF (CIC.LT.0.D0.AND.ZI.EQ.NUCCH) THEN
           
             PRBHDX = 0.D0
           
c             IF (LOPT(ZI,IU).EQ.-1.AND.LOPT(ZI,IL).EQ.-1) THEN
c               DO KHL = 0, NI(ZI,IL)-1
c                 LOPTL = KHL
c                 LOPTU = KHL + 1
c                 CIC   = FNLNL(NI(ZI,IU),LOPTU,NI(ZI,IL),LOPTL,DELE,ZI)
c                 PRBHDX = PRBHDX + EDEN *                   ! EDEN should be replaced by heavy density
c     *             (2.D0*LOPTU+1.D0)/NI(ZI,IU)/NI(ZI,IU) *
c     *             HPEXC(NI(ZI,IU),LOPTU,NI(ZI,IL),LOPTL,IX)
c               ENDDO


c 5f1 -> extra is taken into account below

c             ELSE IF (LOPT(ZI,IU).EQ.-1) THEN
c               LOPTL = LOPT(ZI,IL)
c               LOPTU = LOPTL + 1
c               CIC   = FNLNL(NI(ZI,IU),LOPTU,NI(ZI,IL),LOPTL,DELE,ZI)
c               PRBHDX = EDEN *                               ! EDEN should be replaced by heavy density
c     *             (2.D0*LOPTU+1.D0)/NI(ZI,IU)/NI(ZI,IU) *
c     *             HPEXC(NI(ZI,IU),LOPTU,NI(ZI,IL),LOPTL,IX)
c       if(iu.eq.239.and.il.eq.191) print*,'DX::: ',PRBHDX

c             ELSE IF (LOPT(ZI,IU).NE.-1.AND.LOPT(ZI,IL).NE.-1) THEN
               LOPTL = LOPT(ZI,IL)
               LOPTU = LOPT(ZI,IU)
               PRBHDX = EDEN * RATES(0.d0,UPPLIM(DELE,TC),  ! EDEN should be replaced by heavy density
     *                       'DE-EXCIT','SVFHX',LOGBM)
             ENDIF

             PROBEX(ZI,IL,IU) = PROBEX(ZI,IL,IU) + PRBHDX
           
           ENDIF
           


******  PROBABILITY OF EXCITATION  PROBEX (ZI,IU,IL)    ******

           IX = 0                                       !<----  excitation key

           IF (IREC.EQ.15) THEN
             PROBEX (ZI,IU,IL) = 0.D0
           ELSE
             PROBEX (ZI,IU,IL) = EDEN*RATES(DELE,UPPLIM(DELE,TEV),
     *        'EXCIT','SVFX',LOGBM)

c ---------- adding protons w/ vReg for tokamaks!
             IF (NDEBUG.EQ.8.AND.CIC.LT.0.D0) THEN
               TMPMCF = 0.D0
               IF (VPART(TC,1d0,PMASS).GE.VPART(DELE,1d0,PMASS).AND.VPART(TC,1d0,PMASS).LT.VPART(TC,1d0,EMASS)*SQRENA) THEN
                 TMPMCF =
     *              EDEN * VPART(TC,1d0,PMASS) * 4.09D-13 * DABS(CIC) / DELE *  
     *              ((VPART(TC,1d0,PMASS)-VPART(DELE,1d0,PMASS))/(VPART(TC,1d0,EMASS)*SQRENA-VPART(DELE,1d0,PMASS))) /
     *              ENAT / DELE
               ELSE IF (VPART(TC,1d0,PMASS).GE.VPART(TC,1d0,EMASS)*SQRENA) THEN
                 TMPMCF =
     *              EDEN * VPART(TC,1d0,PMASS) * 4.09D-13 * DABS(CIC) / DELE * 
     *              (PMASS/2.D0/EMASS/TC) * DLOG(EMASS/PMASS*TC/DELE)
               ENDIF
               PROBEX(ZI,IU,IL) = PROBEX(ZI,IU,IL) + TMPMCF
             ENDIF
           END IF

*** ---------------------------------------------------- ***
***                 proton   excitations                 ***
*** ---------------------------------------------------- ***
           PRBHEX = 0.D0

c --- first calculate eikonal excitations (Aug 2009) ---
           IF (IHEXC.EQ.1) THEN 
             IF (ALLOCATED(EXCIH).AND.ABS(EXCIH(ZI,IU,IL,1)) .GT. 1.E-20) THEN
             
c             PRBHEX = EDEN * SIGEIK(ZI,IU,IL,TC) * VPROT(TC,1.5D0)
               PRBHEX = EDEN * 
     *                 SIGEIK(ZI,IU,IL,EHEAVY,EXCIH(ZI,IU,IL,J),EXCIH(ZI,IU,IL,J),EXCIH(ZI,IU,IL,J),
     *                       EXCIH(ZI,IU,IL,J),EXCIH(ZI,IU,IL,J)) * 
     *                 DSQRT(2.D0*EHEAVY/9.38D8)*SLIGHT
c      print*,il,iu,SIGEIK(ZI,IU,IL,EHEAVY),DSQRT(2.D0*EHEAVY/9.38D8)*SLIGHT
              
               PROBEX(ZI,IU,IL) = PROBEX(ZI,IU,IL) + PRBHEX
c       if(il.eq.1.and.iu.eq.16) 
c     *   print*,SIGEIK(ZI,IU,IL,TC),PROBEX(ZI,IU,IL),VPROT(TC,1.5D0)

c --- otherwise calculate using the 2008 results (see JPB 42, 165701)

             ELSE IF (IHEXC.EQ.1.AND.CIC.LT.0.D0.AND.ZI.EQ.NUCCH) THEN

               PRBHEX = 0.D0
             
               LOPTL = LOPT(ZI,IL)
               LOPTU = LOPT(ZI,IU)
               PRBHEX = EDEN * RATES(0.d0,UPPLIM(DELE,TEV),  ! EDEN should be replaced by heavy density
     *                     'EXCIT','SVFHX',LOGBM)

             ENDIF
 
             PROBEX(ZI,IU,IL) = PROBEX(ZI,IU,IL) + PRBHEX
             
           ENDIF

1141       CONTINUE
**** laser photoabsorption
         IF (LASER.AND.LAS_ON) THEN
           DO KLA = 1, NLASTR
c             IUPP = NINT(ALASER(KLA,3))
c             IF (IUPP.LT.0) IUPP = NTRM(ZI) - IUPP
c remove because transitions can happen for any pair of energetically accessible levels
c            IF (ALASER(KLA,0).GT.0.D0. AND.
c    *          (NINT(ALASER(KLA,1)) .NE. ZI .OR. 
c    *           NINT(ALASER(KLA,2)) .NE. IL .OR. 
c    *           IUPP .NE. IU)) CYCLE

             IF (CIC.EQ.0.D0) CYCLE

             IF (T.LT.ALASER(KLA,7)) CYCLE          ! time is smaller

             ALASINT = 0.D0

             IF (NINT(DABS(ALASER(KLA,0))).EQ.1) THEN            ! Rectangle
               IF (T.GT.ALASER(KLA,8)) CYCLE        ! time is longer 
               ALASINT = ALASER(KLA,4)
             ELSE IF (NINT(DABS(ALASER(KLA,0))).EQ.2) THEN        ! Gaussian
               ALASINT = 4.D0*ALASER(KLA,4)*
     *                  (1-DEXP(-2.D0*(T-ALASER(KLA,7))/ALASER(KLA,8)))*
     *                  DEXP(-2.D0*(T-ALASER(KLA,7))/ALASER(KLA,8))
             ENDIF

c      print *,"laser intensity is",alsint
             FRQNCY = DELE*1.602D-12/HPLNCK        ! transition frequency
             DNUD = FRQNCY*7.688D-5*DSQRT(EFFTMP*TEV/2.D0/NUCCH) ! Doppler FWHM

             IF (ALASER(KLA,5).EQ.0.D0) 
     *         ALASER(KLA,5) = SLIGHT*1d8/FRQNCY
             ELASER = 1.D8/ALASER(KLA,5)/8065.5442  ! Laser transition energy


             DNUL = ALASER(KLA,6)*SLIGHT*1d8/ALASER(KLA,5)/ALASER(KLA,5) ! laser FWHM
             SUM2SQ = DNUD*DNUD + DNUL*DNUL
c remove too remote points
             IF (DABS(DELE-ELASER) .GT. 2.D0*(DSQRT(SUM2SQ))) CYCLE

             
c      print *,'old ex:', PROBEX (ZI,IU,IL)
             PROBEX (ZI,IU,IL) = PROBEX (ZI,IU,IL) +
     *         ALASINT*4.34D7*DELE*DELE*DABS(CIC)*
     *         SLIGHT*SLIGHT/2.D0/HPLNCK/FRQNCY**3*
     *         DSQRT(ALN2/SUM2SQ/PI)*
     *         DEXP(-2.D0*TWOLN2*
     *         (FRQNCY-SLIGHT*1d8/ALASER(KLA,5))**2/SUM2SQ)
c      print *,'new ex:', PROBEX (ZI,IU,IL)

             EXIT
           ENDDO
         ENDIF

c         IF(K.EQ.1) WRITE(25,'(3I5,2E16.7)')ZI,IL,IU,
c     *     PROBEX(ZI,IU,IL)/EDEN,PROBDX(ZI,IL,IU)/EDEN

1440     CONTINUE



******  EINSTEIN  A  COEFFICIENT   PRAD(ZI,NIDX(NTRMS,IU,IL))       ******

        IF(ZI.EQ.NUCCH) GOTO 1442
        IF((CIC.GT.0.D0.AND.IU.NE.NTRM0(ZI)).OR.DABS(CIC).LT.1D-80) THEN
          PRAD(ZI,NIDX(NTRMS,IU,IL)) = 0.D0
          CYCLE
        ENDIF

**** OPTICAL DEPTH CALCULATION  TAU0 for Doppler 
**** JQRST 7, 61 (1967)

1442    GT0 = 1.D0
        IF (NOPAC.EQ.0) GOTO 1441

        SIG0 = 2.42D14*DELE
        EINST = 4.34D7*DELE*DELE*DEGN(ZI,IL)*DABS(CIC)/DEGN(ZI,IU)

**** assume that MASS ~ Z*2
        GAMMA = 3.844D-5 * DSQRT(EFFTMP*TEV/NUCCH/2.) * SIG0    ! Doppler HWHM

        GAMMAN = EINST/4/PI          !/1d4         ! natural width HWHM

        IF (NOPAC.GT.0.AND.K.GT.1) 
     *	  GAMMAN = DMIN1(OLDAMT(ZI,IU,IL),DMIN1(ENEAR(ZI,IU),ENEAR(ZI,IL)))


        DAMP = GAMMAN/GAMMA*.8325546D0            ! damping constant

        TAU0 = DSQRT(NUCCH/TEV/EFFTMP)*1.90D-12*
     *    DABS(CIC)/DELE*RADIUS*EFFION
        TAU0 = TAU0*
     *    (POP(NMT(ZI,IL))-DEGN(ZI,IL)/DEGN(ZI,IU)*POP(NMT(ZI,IU)))

**** ratio Voigt/Doppler at the line center = VOIGT(0.d0,DAMP)
**** in units of Drayson's paper

        TAU0 = TAU0 * VOIGT(0.D0,DAMP)

**** escape factor from TRACE ****

        GT0 = ESCAPE(TAU0,DAMP)

c        IF (TAU0.LT.0) THEN
c          GT0 = 1.D0
c
c        ELSE IF(DAMP.LT.0.005D0) THEN
c          GT0=.6355*(2d0-.411*DEXP(-2.841D-3*TAU0))
c     *         /(1D0+.7207*TAU0**0.9747)
c
c        ELSE IF(DAMP.LT.0.025D0) THEN
c          GT0=1.038*(2.D0-1.028*DEXP(-2.677D-3*TAU0))
c     *        /(1D0+.7407*TAU0**.9751)
c
c        ELSE IF(DAMP.LT.0.1D0) THEN
c          GT0=1.836*(2d0-1.448*DEXP(-1.607D-3*TAU0))
c     *        /(1D0+.7188*TAU0**.9471)
c
c        ELSE IF(DAMP.LT.0.25D0) THEN
c          GT0=2.170*(2D0-1.532*DEXP(-2.809D-3*TAU0))
c     *        /(1D0+.701*TAU0**.9066)
c
c        ELSE IF(DAMP.LT.0.5D0) THEN
c          GT0=1.71*(2D0-1.401*DEXP(-3.709D-3*TAU0))
c     *        /(1D0+.6887*TAU0**.8313)
c
c        ELSE IF(DAMP.LT.1.D0) THEN
c          GT0=1.419*(2D0-1.274*DEXP(-3.859D-3*TAU0))
c     *        /(1D0+.6651*TAU0**.7783)
c
c        ELSE
c          GT0=1.352*(2D0-1.24*DEXP(-3.995D-3*TAU0))
c     *        /(1D0+.599*TAU0**.7587)

**** escape factor from Apruzese ****

c            ELSE IF(DAMP.LT.0.49D0) THEN
c                TAUCR=0.83D0/DAMP/(1.D0+DSQRT(DAMP))
c             IF (TAU0.LE.1.D0) THEN
c                       GT0=1.D0/(1.D0+1.5D0*TAU0)
c               ELSE IF (TAU0.LE.TAUCR) THEN
c                       GT0=0.4D0/TAU0
c               ELSE IF (TAU0.GT.TAUCR) THEN
c                       GT0=0.4D0/DSQRT(TAU0*TAUCR)
c               ENDIF
c           ELSE IF (DAMP.GE.0.49D0) THEN
c               IF(TAU0.LE.1.D0) THEN
c                       GT0=1.D0/(1.d0+TAU0)
c               ELSE IF (TAU0.GT.1.D0) THEN
c                       GT0=0.5D0/DSQRT(TAU0)
c               ENDIF
c           ELSE IF (TAU0.LT.5.18D0) THEN
c            GT0 = 1.D0/(1.D0+.65D0*TAU0+0.29D0*TAU0*TAU0)
c           ELSE
c            GT0 = 0.546847D0/TAU0/DSQRT(DLOG(TAU0))
c         ENDIF

1443     TAUNUL(ZI,NIDX(NTRMS,IU,IL)) = TAU0
c         ESCAPE(ZI,IL,IU) = GT0     

1441     CONTINUE


*** H-like ions: for O.Marchuk 2008; Rydberg n' into lower resolved nl with zeta*stat + (1-zeta)*corona

         IF (NUCCH.EQ.18.AND.ZI.EQ.NUCCH.AND.
     *        (QNMB(ZI,IU)(3:7)  .EQ. 'extra').AND.
     *        (QNMB(ZI,IL)(3:7)  .NE. 'extra')) THEN

           READ(QNMB0(ZI,IL),'(5X,A1)') LTEMP ! l-value for the lower
           LTMP = LANG(LTEMP)
           
c 1 is for LTMP - 1, 2 is for LTMP + 1

           PRAD(ZI,NIDX(NTRMS,IU,IL)) = 0.D0
           GNLZET1 = 0.D0
           GNLZET2 = 0.D0

           ANLTOT1 = 0.D0    ! rad rate from n'(l-1) 
           ANLTOT2 = 0.D0    ! rad rate from n'(l+1) 
           CNLTOT1 = 0.D0    ! coll rate from n'(l-1)
           CNLTOT2 = 0.D0    ! coll rate from n'(l+1)

           ZETA1   = 0.D0
           ZETA2   = 0.D0
           
c ------- ********** ZETA factor ********** -------

           ZFACT = 10.D0


           IF (LTMP.GT.0) THEN
             ANLTOT1 = ANL(NI0(ZI,IU),LTMP-1,ZI)
             CNLTOT1 = CNLH(NI0(ZI,IU),LTMP-1)*EDEN
           ENDIF
           
           ! there's always higher l for nigher n
           ANLTOT2 = ANL(NI0(ZI,IU),LTMP+1,ZI)
           CNLTOT2 = CNLH(NI0(ZI,IU),LTMP+1)*EDEN

           IF (LTMP.GT.0) ZETA1 = CNLTOT1/(ANLTOT1 + CNLTOT1)
c           ZETA1 = DEXP(-(1.D0-ZETA1)/ZETA1)
           ZETA1 = ZETA1**ZFACT
           ZETA2 = CNLTOT2/(ANLTOT2 + CNLTOT2)
           ZETA2 = ZETA2**ZFACT
c           ZETA2 = DEXP(-(1.D0-ZETA2)/ZETA2)
c           print '(3(1PE12.3))',zeta1,cnltot1,anltot1
c           print '(3(1PE12.3))',zeta2,cnltot2,anltot2
           
c           ZETA1   = 1.D0
c           ZETA2   = 1.D0

c --- first calculate the sum of PNLPN which is != 1 due to fit inaccuracies
c --- and then normalize accordingly

           TOTPNL = TPNLPN(NI0(ZI,IU))

           IF (LTMP.GT.0) THEN
            GNLZET1 = (2.D0*(LTMP-1) + 1.D0)/NI0(ZI,IU)/NI0(ZI,IU)*ZETA1
            GNLZET1 = GNLZET1 + PNLPN(NI0(ZI,IU),LTMP-1)/TOTPNL
     *                          *(1.D0-ZETA1)
           ENDIF
           IF (LTMP.LT.NI0(ZI,IU)-1) THEN
            GNLZET2 = (2.D0*(LTMP+1) + 1.D0)/NI0(ZI,IU)/NI0(ZI,IU)*ZETA2
            GNLZET2 = GNLZET2 + PNLPN(NI0(ZI,IU),LTMP+1)/TOTPNL
     *                          *(1.D0-ZETA2)
           ENDIF

           F1 = 0.D0
           F2 = 0.D0
           
           IF(LTMP-1.GE.0) THEN
             F1 = FNLNL(NI0(ZI,IU),LTMP-1,NI0(ZI,IL),LTMP,DELE,ZI)
             PRAD(ZI,NIDX(NTRMS,IU,IL))=GNLZET1 * ARADNL(DELE,F1,DEGN(ZI,IL),LTMP-1)
           ENDIF
           IF(LTMP+1.LE.NI0(ZI,IU)-1) THEN
             F2 = FNLNL(NI0(ZI,IU),LTMP+1,NI0(ZI,IL),LTMP,DELE,ZI)
             PRAD(ZI,NIDX(NTRMS,IU,IL)) = PRAD(ZI,NIDX(NTRMS,IU,IL)) + 
     *           GNLZET2 * ARADNL(DELE,F2,DEGN(ZI,IL),LTMP+1)
           ENDIF

c --- properly weighted rad rate
           PRAD(ZI,NIDX(NTRMS,IU,IL))=GNLZET1 * ARADNL(DELE,F1,DEGN(ZI,IL),LTMP-1) +
     *                    GNLZET2 * ARADNL(DELE,F2,DEGN(ZI,IL),LTMP+1)

           CICMOD = 0.D0
           CICMOD = PRAD(ZI,NIDX(NTRMS,IU,IL))*DEGN(ZI,IU)/(4.34D7*DELE*DELE)/
     *        DEGN(ZI,IL)
     
           ! the deexcitation is ALSO modified!!!
           
           IF (.NOT.LRESCL) 
     *          PROBEX(ZI,IL,IU) = PROBEX(ZI,IL,IU)*CICMOD/DABS(CIC)

c      if (NI0(ZI,IU).eq.21)
c     *  print '(I3,I3,I3,8(1PE10.3))',NI0(ZI,IU),NI0(ZI,IL),LTMP,
c     *     zeta1,zeta2,cnltot1,anltot1,cnltot2,anltot2,cicmod,-cic
           
         ELSE
           PRAD(ZI,NIDX(NTRMS,IU,IL)) = 
     *       4.34D7*DELE*DELE*DEGN(ZI,IL)*DABS(CIC)/DEGN(ZI,IU)*GT0
c         if(zi.eq.48.and.il.eq.1.and.iu.eq.2) print*,'++ ',PRAD(ZI,NIDX(NTRMS,IU,IL))

! determining the closest exc/dxc level to keep width reasonable
			IF (DABS(CIC).GT.1.D-3) THEN
			  IF (DELE*EVTOHZ.LT.ENEAR(ZI,IU)) ENEAR(ZI,IU) = DELE*EVTOHZ
			  IF (DELE*EVTOHZ.LT.ENEAR(ZI,IL)) ENEAR(ZI,IL) = DELE*EVTOHZ
			ENDIF
 
         ENDIF
     
c         if(zi.eq.48.and.il.eq.1.and.iu.eq.2) print*,'+++bb ',PRAD(ZI,NIDX(NTRMS,IU,IL)),lrand
         IF (LRAND) PRAD(ZI,NIDX(NTRMS,IU,IL)) = PRAD(ZI,NIDX(NTRMS,IU,IL)) * RANDFU(RARA,ZI)
     
c         if(zi.eq.48.and.il.eq.1.and.iu.eq.2) print*,'+++b ',PRAD(ZI,NIDX(NTRMS,IU,IL))
c
c radiative losses are proportional to the ion density
c
c         RLOSS(ZI) = RLOSS(ZI) + 1.6022D-12*DELE*PRAD(ZI,NIDX(NTRMS,IU,IL))*
c     *     POP(NMT(ZI,IU))*EFFION

**** photoexcitation and stimulated emission for
**** a Planck-like source with temperature Tp

c         if(zi.eq.48.and.il.eq.1.and.iu.eq.2) print*,'+++c ',PRAD(ZI,NIDX(NTRMS,IU,IL))
         IF (PLANCK.GT.1D-20) THEN
           PLDIST = 1.D0/(DEXP(DELE/TEMPLN)-1.D0)
           PROBEX (ZI,IU,IL) = PROBEX (ZI,IU,IL) + 
     *       PRAD(ZI,NIDX(NTRMS,IU,IL))*DEGN(ZI,IU)/DEGN(ZI,IL) * PLANCK * PLDIST
           PRAD(ZI,NIDX(NTRMS,IU,IL)) = PRAD(ZI,NIDX(NTRMS,IU,IL)) * (1.D0 + PLANCK*PLDIST)
         ENDIF

c         if(zi.eq.48.and.il.eq.1.and.iu.eq.2) print*,'+++e ',PRAD(ZI,NIDX(NTRMS,IU,IL))
**** laser induced emission 
         IF (LASER.AND.LAS_ON) THEN
           DO KLA = 1, NLASTR
c             IUPP = NINT(ALASER(KLA,3))
c             IF (IUPP.LT.0) IUPP = NTRM(ZI) - IUPP
c             IF (ALASER(KLA,0).GT.0.D0. AND.
c     *          (NINT(ALASER(KLA,1)) .NE. ZI .OR. 
c     *           NINT(ALASER(KLA,2)) .NE. IL .OR. 
c     *           IUPP .NE. IU)) CYCLE

             IF (T.LT.ALASER(KLA,7)) CYCLE          ! time is smaller

             ALASINT = 0.D0

             IF (NINT(DABS(ALASER(KLA,0))).EQ.1) THEN            ! Rectangle
               IF (T.GT.ALASER(KLA,8)) CYCLE        ! time is longer 
               ALASINT = ALASER(KLA,4)
             ELSE IF (NINT(DABS(ALASER(KLA,0))).EQ.2) THEN        ! Gaussian
               ALASINT = 4.D0*ALASER(KLA,4)*
     *                  (1-DEXP(-2.D0*(T-ALASER(KLA,7))/ALASER(KLA,8)))*
     *                  DEXP(-2.D0*(T-ALASER(KLA,7))/ALASER(KLA,8))
             ENDIF

c      print *,"laser intensity is",alsint
             FRQNCY = DELE*1.602D-12/HPLNCK        ! transition frequency
             DNUD = FRQNCY*7.688D-5*DSQRT(EFFTMP*TEV/2.D0/NUCCH) ! Doppler FWHM

             IF (ALASER(KLA,5).EQ.0.D0) 
     *         ALASER(KLA,5) = SLIGHT*1d8/FRQNCY
             ELASER = 1.D8/ALASER(KLA,5)/8065.5442  ! Laser transition energy


             DNUL = ALASER(KLA,6)*SLIGHT*1d8/ALASER(KLA,5)/ALASER(KLA,5) ! laser FWHM
             SUM2SQ = DNUD*DNUD + DNUL*DNUL
c remove too remote points
             IF (DABS(DELE-ELASER) .GT. 2.D0*(DSQRT(SUM2SQ))) CYCLE

c         if(zi.eq.48.and.il.eq.1.and.iu.eq.2) print*,'+++a ',PRAD(ZI,NIDX(NTRMS,IU,IL))
             PRAD(ZI,NIDX(NTRMS,IU,IL)) = PRAD(ZI,NIDX(NTRMS,IU,IL)) +
     *         ALASINT*4.34D7*DELE*DELE*DABS(CIC)*
     *         SLIGHT*SLIGHT/2.D0/HPLNCK/FRQNCY**3*
     *         DSQRT(ALN2/SUM2SQ/PI)*DEXP(-2.D0*TWOLN2*
     *         (FRQNCY-SLIGHT*1d8/ALASER(KLA,5))**2/SUM2SQ)*
     *         DEGN(ZI,IL)/DEGN(ZI,IU)

            EXIT
c         if(zi.eq.48.and.il.eq.1.and.iu.eq.2) print*,'+++ ',PRAD(ZI,NIDX(NTRMS,IU,IL))
           ENDDO
         ENDIF

         IF (IREC.EQ.7) PRAD(ZI,NIDX(NTRMS,IU,IL)) = 0.D0

*** random number

         IF (LRAND) THEN
           RANEXD = RANDFU(RARA,ZI)
           PROBEX(ZI,IL,IU) = PROBEX(ZI,IL,IU) * RANEXD
           PROBEX(ZI,IU,IL) = PROBEX(ZI,IU,IL) * RANEXD
         ENDIF


******** adding titles with optical depth to printout for files *****

         IF (K.EQ.1) THEN                          ! only at first step
           IF (IU.GT.NTRM(ZI)) THEN 
             IU1 = NNTRMS + IU - NTRM(ZI)
           ELSE
             IU1 = IU
           ENDIF
           IF (NOPAC.NE.0.AND.ITPR(ZI,IU1).GT.0) THEN   ! only for opacity calculations
             WRITE (NFILEV(ZI,IU1),'(2X,A14,8X,$)') QNMB(ZI,IL)
           ENDIF
         ENDIF
         
         TOTRAD(NMT(ZI,IU)) = TOTRAD(NMT(ZI,IU)) + PRAD(ZI,NIDX(NTRMS,IU,IL))
         

         COLEAV(NMT(ZI,IL)) = COLEAV(NMT(ZI,IL)) + PROBEX(ZI,IU,IL)
         COLEAV(NMT(ZI,IU)) = COLEAV(NMT(ZI,IU)) + PROBEX(ZI,IL,IU)

        ENDDO

c        print*,' --', PRAD(48,1)

      ENDDO

*** end of collisions + radiative

*------- adding new line -------------------------

        IF (K.EQ.1) THEN
          DO KV = 1, NTOTRM(ZI)
            IF (KV.GT.NTRM(ZI)) THEN 
              KV1 = NNTRMS + KV - NTRM(ZI)
            ELSE
              KV1 = KV
            ENDIF
            IF (ITPR(ZI,KV1).GT.0) WRITE (NFILEV(ZI,KV1),'(1x)')
          ENDDO
        ENDIF

c        RLOSST = RLOSST + RLOSS(ZI)
c        ELOSST = ELOSST + ELOSS(ZI)

      ENDDO

c        IF(K.EQ.1) CLOSE(25)


      DEALLOCATE(XCF,STAT=IFLAG)
        CALL CHDALL('XCF',IFLAG)
      DEALLOCATE(CI,STAT=IFLAG)
        CALL CHDALL('CI',IFLAG)

      IF(IHEXC.EQ.1.AND.ALLOCATED(EXCIH)) THEN
        DEALLOCATE(EXCIH,STAT=IFLAG)
        CALL CHDALL('EXCIH',IFLAG)
      ENDIF

      CALL DO_TIME('',0)


***********************************************************
**** PROBABILITY OF DIELECTRONIC RECOMBINATION         ****
**** FOR IONS WITH _NO_ AUTOIONIZING STATES INCLUDED   ****
***********************************************************


      IF (IREC.EQ.3.OR.IREC.EQ.5.OR.IREC.EQ.6
     *   .OR.IREC.EQ.7.OR.IREC.EQ.10) GOTO 2122

        PRINT '(A,$)',' !!! Dielectronic Recombination...'

      DO ZI=NSPMIN,NSPMAX-1
        IF (NATRM(ZI) > 0.OR.(ZI.EQ.NUCCH)) CYCLE
        IF ( IABS(NDIREC).EQ.1 .OR. 
     *      (IABS(NDIREC).EQ.2 .AND. NUCCH-ZI+1.GT.13) .OR.
     *      (IABS(NDIREC).EQ.3 .AND. NUCCH.GT.28 .AND. NUCCH-ZI+1.GT.13) .OR.
     *      (IABS(NDIREC).EQ.4 .AND. NUCCH.GT.28 .AND. NUCCH-ZI+1.GT.13)
     *     ) THEN     ! Burgess et al.
          LocDR = 1
        ELSE IF (IABS(NDIREC) .EQ. 2 .OR. 
     *          ((IABS(NDIREC) .EQ. 3 .OR. IABS(NDIREC) .EQ. 4) 
     *                                   .AND. NUCCH .GT. 28)) THEN  ! Hahn
          LocDR = 2
        ELSE IF (IABS(NDIREC) .EQ. 3 .OR. 
     *          (IABS(NDIREC) .EQ. 4 .AND. NUCCH-ZI+1 .GT. 10)) THEN   ! Mazzotta
          LocDR = 3
        ELSE IF (IABS(NDIREC) .EQ. 4) THEN   ! Gu (ApJ, 590, 1131 (2003))
          LocDR = 4
        ENDIF
     
     
        PROBDR(ZI,1) = DIELREC(TEV,LocDR)*(1.D0-BP1)
        IF (PT2.GT.1.D-10) 
     *    PROBDR(ZI,1)=(1.D0-PT2)*PROBDR(ZI,1)+
     *                 PT2*DIELREC(TEV2,LocDR)
     
        IF (LRAND) PROBDR(ZI,1) = PROBDR(ZI,1) * RANDFU(RARA,ZI)
     
      ENDDO
      
      
      CALL DO_TIME('',0)


2122  CONTINUE

      PRINT *,'=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-'
      PRINT *,'=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-'
      PRINT *,'=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-'

      CALL DO_TIME('Starting matrix at',0)

********************************************************
***   LOADING OF MATRIX  AMAT(NMT(K2,J),NMT(K1,I))  ****
***   COEFFICIENTS OF RATE EQUATIONS.               ****
***   K1,I - INITIAL STATE, K2,J - FINAL STATE      ****

      DO 15 ZI = NSPMIN,NSPMAX

      IF (ZI+3.GT.NSPMAX) GOTO 1517

**** MULTIPLE IONIZATION ****

c      DO ZIM = ZI+3,NSPMAX
c        AMAT(NMT(ZIM,1),NMT(ZI,1)) = 
c     *    AMAT(NMT(ZIM,1),NMT(ZI,1)) + PROBMI(ZI,ZIM)
c        AMAT(NMT(ZI,1),NMT(ZI,1))  = 
c     *    AMAT(NMT(ZI,1),NMT(ZI,1))  - PROBMI(ZI,ZIM)
c      ENDDO

1517  IF (ZI.GE.NELMAX) GOTO 1515

****  DIELECTRONIC RECOMBINATION ****

      IF (NATRM(ZI).NE.0) GOTO 1515
      AMAT(NMT(ZI+1,1),NMT(ZI+1,1)) = 
     *  AMAT(NMT(ZI+1,1),NMT(ZI+1,1)) - PROBDR(ZI,1)

      DD1 = 0.D0

** here there may be some problems with loosing of probabilities!!!!!!!!!!!

      IF (NDIREC.LT.0) THEN
      
        AMAT(NMT(ZI,1),NMT(ZI+1,1)) = 
     *    AMAT(NMT(ZI,1),NMT(ZI+1,1)) + PROBDR(ZI,1)

      ELSE

        SELECT CASE(NUCCH-ZI+1)           ! number of electrons

         CASE(2)

          DO KU=1,NTRM(ZI)
            IF (NI(ZI,KU).EQ.2) DD1 = DD1 + DEGN(ZI,KU)
          ENDDO

          DO KG=1,NTRM(ZI)
            IF (NI(ZI,KG).EQ.2) AMAT(NMT(ZI,KG),NMT(ZI+1,1)) =
     *        AMAT(NMT(ZI,KG),NMT(ZI+1,1)) + 
     *        PROBDR(ZI,1)*DEGN(ZI,KG)/DD1
          ENDDO
          IF (DD1.LT..1D0) AMAT(NMT(ZI,1),NMT(ZI+1,1)) =
     *       AMAT(NMT(ZI,1),NMT(ZI+1,1)) + PROBDR(ZI,1)*DEGN(ZI,1)

         CASE(3)

          DD1 = DEGN(ZI,1)+DEGN(ZI,2)
          DO KG=1,MIN(2,NTRM(ZI))
           AMAT(NMT(ZI,KG),NMT(ZI+1,1)) =
     *       AMAT(NMT(ZI,KG),NMT(ZI+1,1)) + PROBDR(ZI,1)*DEGN(ZI,KG)/DD1
          ENDDO

         CASE (4:)

***** for small Te DR goes into aggregate, otherwise into low 
***** this is not implemented yet &&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
          AMAT(NMT(ZI,NTRM(ZI)),NMT(ZI+1,1)) = 
     *      AMAT(NMT(ZI,NTRM(ZI)),NMT(ZI+1,1)) + PROBDR(ZI,1)

        END SELECT

      ENDIF

1515   CONTINUE

c              if(zi.eq.48.and.i.eq.1.and.j.eq.2) print*,' -- ',PRAD(ZI,NIDX(NTRMS,2,I))


      DO I=1,NTOTRM(ZI)

****  DOUBLE IONIZATION  ****
c        IF (ZI+2.GT.NSPMAX) GOTO 1616
c        AMAT(NMT(ZI+2,1),NMT(ZI,I)) = PROB2I(ZI,I)
c        AMAT(NMT(ZI,I),NMT(ZI,I))=AMAT(NMT(ZI,I),NMT(ZI,I))-PROB2I(ZI,I)
        
1616    IF ((ZI.EQ.NELMAX.AND.LOGELM).OR.ZI.EQ.NSPMAX) GOTO 617

        DO I1=1,NTOTRM(ZI+1)

**** IONIZATION + 3-BODY RECOMBINATION + AUTOIONIZATION **** ionization includes photoionization!
**** + DIELECTRONIC CAPTURE + RADIATIVE RECOMBINATION   ****
         AMAT(NMT(ZI+1,I1),NMT(ZI,I)) = 
     *   AMAT(NMT(ZI+1,I1),NMT(ZI,I)) + PROBI(ZI,I1,I) + PROBPI(ZI,I1,I)

         AMAT(NMT(ZI,I),NMT(ZI,I)) = 
     *   AMAT(NMT(ZI,I),NMT(ZI,I)) - PROBI(ZI,I1,I) - PROBPI(ZI,I1,I)

         AMAT(NMT(ZI,I),NMT(ZI+1,I1)) =
     *   AMAT(NMT(ZI,I),NMT(ZI+1,I1)) + PROB3B(ZI,I1,I) 
     *     + PROBRR(ZI,I1,I)

         AMAT(NMT(ZI+1,I1),NMT(ZI+1,I1)) =
     *   AMAT(NMT(ZI+1,I1),NMT(ZI+1,I1)) - PROB3B(ZI,I1,I) 
     *     - PROBRR(ZI,I1,I)

**** AUTOIONIZATION + DIELECTRONIC CAPTURE ****
         IF (I.GT.NTRM(ZI)) THEN
           AMAT(NMT(ZI+1,I1),NMT(ZI,I)) = 
     *     AMAT(NMT(ZI+1,I1),NMT(ZI,I)) + PROBAI(ZI,I1,I-NTRM(ZI))

           AMAT(NMT(ZI,I),NMT(ZI,I)) = 
     *     AMAT(NMT(ZI,I),NMT(ZI,I)) - PROBAI(ZI,I1,I-NTRM(ZI))

           AMAT(NMT(ZI,I),NMT(ZI+1,I1)) =
     *     AMAT(NMT(ZI,I),NMT(ZI+1,I1)) + PROBDC(ZI,I1,I-NTRM(ZI))

           AMAT(NMT(ZI+1,I1),NMT(ZI+1,I1)) =
     *     AMAT(NMT(ZI+1,I1),NMT(ZI+1,I1)) - PROBDC(ZI,I1,I-NTRM(ZI))

         ENDIF
        ENDDO

617     DO J=I+1,NTOTRM(ZI)

**** EXCITATION + DE-EXCITATION + RADIATIVE DECAY ****

         AMAT(NMT(ZI,I),NMT(ZI,J)) = PROBEX(ZI,I,J) + PRAD(ZI,NIDX(NTRMS,J,I))

         AMAT(NMT(ZI,J),NMT(ZI,J)) = 
     *   AMAT(NMT(ZI,J),NMT(ZI,J)) - PROBEX(ZI,I,J) - PRAD(ZI,NIDX(NTRMS,J,I))

         AMAT(NMT(ZI,J),NMT(ZI,I)) = PROBEX(ZI,J,I)

         AMAT(NMT(ZI,I),NMT(ZI,I)) = 
     *   AMAT(NMT(ZI,I),NMT(ZI,I)) - PROBEX(ZI,J,I)

        ENDDO
       ENDDO

15    CONTINUE

      CALL DO_TIME('Finished matrix at',0)

      IF (NCROSS.EQ.5) GOTO 252
      


**** printout of the rate matrix

      IF (NEED.EQ.2.OR.NEED.EQ.3) THEN
        WRITE(FNAMER,'("ratmat",I2.2,".dat")') K
        OPEN (27, FILE=FNAMER)
        DO IL = 1,NDIM1
            if (AMAT(IL,IL).EQ.0.D0) print *,IL,nm1(IL),nm2(IL)
          DO IU = 1,NDIM1
            IF (NEED.EQ.3.AND.IL.NE.IU) CYCLE 
            WRITE (27,'(2I6,2X,1PE11.4)') IL,IU,AMAT(IU,IL)
          ENDDO
        ENDDO
        CLOSE (27,STATUS='KEEP')
c        STOP 'Finished rate matrix output. Exiting...'
      END IF

  
      IF (NOPAC.GT.0) THEN
        DO ZI = NSPMIN,NSPMAX
          DO IL = 1,NTOTRM(ZI)-1
            DO IU = IL+1,NTOTRM(ZI)
              OLDAMT(ZI,IU,IL) = (DABS(AMAT(NMT(ZI,IU),NMT(ZI,IU))) +
     *          DABS(AMAT(NMT(ZI,IL),NMT(ZI,IL))))/4.D0/PI
            ENDDO
          ENDDO
        ENDDO
      ENDIF


**** cacluates EEDF
      IF (NEED.EQ.1) THEN
        WRITE (FNAME1,'(1PE14.8,".eed")') T
        OPEN (27,FILE=FNAME1)
        IF (BP.LT.1D-10) THEN
          CALL UNIDAT(100,1d-5,TEV,1,27)
          IF (PT2.GT.1D-10) 
     *      CALL UNIDAT(1000,TEV,TEV2,1,27)
          CALL UNIDAT(1000,DMAX1(TEV,TEV2),DMAX1(TEV,TEV2)*20,1,27)
        ELSE 
          CALL UNIDAT(1000,1d-5,DMIN1(TEV,BC),1,27)
          CALL UNIDAT(1000,DMIN1(TEV,BC),DMAX1(TEV,BC),1,27)
          CALL UNIDAT(1000,DMAX1(TEV,BC),
     *                DMAX1(20*TEV,2*(BC+BFW/2.D0)),1,27)
        ENDIF
        CLOSE (27,STATUS='KEEP')
      ENDIF


*********************  BEGIN *************************
**** passes to calculate CRE or LTE 
c      IF ((NCROSS.GE.2.AND.NCROSS.NE.6).AND.K.EQ.1) GOTO 85
      IF ((NCROSS.GE.2.AND.K.EQ.1) .OR. NCROSS.EQ.6) GOTO 85
      
 99   IFAIL = -1
      PRINT '(a,/,a,i4,a,i4,a,/)',
     *   '-------------------------------------',
     *   "  ---  Step No.",k," of ",ndt,"..."
      TOTIN = 0.D0
      DO KQ = 1,NDIM1
       TOTIN = TOTIN+POP(KQ)
c       if(pop(kq).ne.0.d0) print*,kq,pop(kq)
      END DO

**************************************************
485   CONTINUE
      T=T*SCL                    ! Scaling times
      TEND=TEND*SCL
**************************************************

      ISTATE = 1
**** if CRE only, no time dependence -- no integration is required
      IF ( 
     *      ((NCROSS.EQ.2.OR.NCROSS.EQ.4)
     *      .AND.(.NOT.LOGTDP)
     *      .AND.(.NOT.LASWASON)  ! laser was NOT turned on
     *      .AND.NDDEP.LE.1
     *      .AND.(NEXCL.NE.0.OR.ADEN.LT.1.D-2*EDEN)
     *      .AND.IABS(NOPAC).EQ.0) ! this for electrons due to ionization

     *      .OR.NCROSS.EQ.6  
     * ) THEN 
        IFAIL = 0
        NCROSS = -NCROSS ! NCROSS negative = skipping integration
        T = TEND
        LSKIP = .TRUE.
        PRINT *,'        STEADY: Skipping integration...'
        GOTO 486
      ELSEIF (NOPAC.NE.0) THEN
        PRINT *,'     Performing integration for opacity calculations...'
      ENDIF

      NWORK = 22 + 9 * NDIM1 + 2 * NDIM1**2     !+   1000
      LIW   = 100 + NDIM1

      CALL DIFGEAR(T,TEND,NDIM1,POP,TOLSI,FCT,NWORK,LIW,ISTATE,K)

      IRUN = 1

486   CONTINUE

**************************************************
      T=T*DSCL                   ! Rescaling times back
      TEND=TEND*DSCL
**************************************************
      CALL DO_TIME('Finished integration at',0)


**** start fighting computational problems... ****
      IF(ISTATE.LT.0) THEN
        IF(TOLSI.LT.0.D0) THEN
          TOLSI = -TOLSI
          PRINT '('' TOLSI has changed the sign. Fixed...'')'
          GOTO 485 !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
        ELSEIF (IFAIL.GE.7) THEN
          PRINT *,'IFAIL=',IFAIL,' : Exiting...'
          EXIT
        ENDIF

        PRINT '('' At exit from S/R DVODE ISTATE='',I3,
     *   ''  ***  Continue? (Y/N):'',$)', ISTATE
        READ (*,'(A1)') ANSW

        IF(ANSW.NE.'Y'.AND.ANSW.NE.'y') THEN 
          TEND = T
          GOTO 167 !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
        ENDIF

        PRINT '('' TOLSI(old)='',1PD8.1,
     *   '' Change TOLSI and come back? (Y/N):'',$)',TOLSI
        READ (*,'(A1)') ANSW
        IF(ANSW.NE.'Y'.AND.ANSW.NE.'y') GOTO 84
        PRINT '('' * TOLSI(new)='',$)'
        READ (*,*) TOLSI
        GOTO 99 !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
84      PRINT '('' SCL(old)='',1PD6.0,
     *   '' Change SCALE FACTOR and come back? (Y/N):'',$)',SCL
        READ (*,'(A1)') ANSW
        IF(ANSW.NE.'Y'.AND.ANSW.NE.'y') GOTO 85
        PRINT '('' * SCL(new) = '',$)'
        READ (*,*) SCL
        DSCL = 1.D0/SCL
        GOTO 99 !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
      ENDIF

**** PRINTOUT ****

85    NMINPOP = 1

      TOT=0.D0
      DO LY=1,NDIM1
        IF (POP(LY).GT.POP(NMINPOP)) NMINPOP = LY  !<-- for STEADY, turns out maxpop is better than minpop
        IF(POP(LY).LT.-1.D-20) THEN
          PRINT '('' POPULATION OF THE LEVEL WITH ZSP='',I2,'' AND #='',
     *    I3,''  IS very NEGATIVE: '',1PD15.7)',NM1(LY),NM2(LY),POP(LY)
          PRINT '('' Try to decrease the time step...'')'
          PRINT '('' ==== Now I will change the sign of POP ==='')'
c          STOP 'ERROR in QUASI'
          POP(LY) = -POP(LY)
        ENDIF 
        TOT=TOT+POP(LY)
      ENDDO

      IF (((NCROSS.GE.2).AND.K.EQ.1) .OR. NCROSS.EQ.6) TOTIN = TOT

      WRITE (12,*)
      WRITE (12,*) '    TOTin = ',totin,'*** TOTout = ',TOT
      IF (NDEBUG.EQ.1) print *,'  totin=',totin,' **  totout=',tot
      
c  calculation of partition functions for all ions

c      WRITE (12,'(/,A)') 'Partition function:'
c      DO KP = NSPMIN,NSPMAX
c        PARTFN = 0.D0
c        DO KP1 = 1, NTOTRM(KP)
c          PARTFN = PARTFN + DEGN(KP,KP1)*DEXP(-ENRG(KP,KP1)/TEV)
c        ENDDO
c        WRITE (12,1221) 'Z =',KP,'   PF(Z) =',PARTFN
c      ENDDO

c1221  FORMAT (A3,I2,A10,1PE11.4)
      WRITE (12,*)
      
      IF (NM1(NMINPOP).GE.NSPMIN+2) THEN
        NMINPOP = NMT(NM1(NMINPOP)-1,1)
        IF (NMNPP.NE.0) NMINPOP = NMNPP
      ELSE
        NMINPOP = NMT(NSPMIN+1,1)
      ENDIF
      
      NMNPOP1 = NMT(NM1(NMINPOP)-1,1)
      IF (NM1(NMINPOP).EQ.NSPMIN) NMNPOP1 = NMT(NM1(NMINPOP)+1,1)

c      NMINPOP = NMINPOP/1.2 + 1

        IF (.NOT.LSKIP) THEN
          print *,' --------------- ================== -----------------'
          CALL DO_TIME('Calling STEADY at',0)
          CALL STEADY(NDIM1,POPST,NMINPOP)
          CALL DO_TIME('Calling LTE at   ',0)
          CALL LTE(POPLTE,POP)
        ENDIF

*** Return with CRE or LTE pops as initial composition

       IF (((NCROSS.GE.2).AND.K.EQ.1).OR.NCROSS.EQ.6) THEN
         IF (NCROSS.EQ.2.OR.NCROSS.EQ.4.OR.NCROSS.EQ.6) THEN
           POP = POPST
         ELSE IF (NCROSS.EQ.3) THEN
           DO K116 = 1,NDIM1
             POP(K116) = POPLTE(NM1(K116),NM2(K116))
           ENDDO
         ENDIF
         IF (IRUN.NE.1) GOTO 99
       ELSE IF (NCROSS.LT.0) THEN
         NCROSS = -NCROSS
         IF (NCROSS.EQ.6) POP = POPST
       ENDIF

       IF (ISOURC.EQ.0) THEN
         DO K8=1,NDIM1
           POP(K8)=DABS(POP(K8))/TOT   !<------    Restoring total population = 1
         ENDDO
       ENDIF
       
c      IF (LOGIPR) CYCLE  !<---Selecting 5th or 10th or 20th
       CALL COR(POPCE)

*** calculate ion populations: produces POPT
      CALL POPION(NSPMIN,NSPMAX,NTOTRM,POPT,POP)


**** SOME PRINTOUT ****************************************

      IF (LOGIPR) GOTO 224  !<---Selecting 5th or 10th or 20th

252   ALLOCATE(ROBI(NIMIN:NIMAX,NTRMS),STAT=IFLAG)
        CALL CHALL('ROBI',IFLAG)
      ALLOCATE(ROB3B(NIMIN:NIMAX,NTRMS),STAT=IFLAG)
        CALL CHALL('ROB3B',IFLAG)
      ALLOCATE(ROBRR(NIMIN:NIMAX,NTRMS),STAT=IFLAG)
        CALL CHALL('ROBRR',IFLAG)
      ALLOCATE(ROBDR(NIMIN:NIMAX,NTRMS),STAT=IFLAG)
        CALL CHALL('ROBDR',IFLAG)

      WRITE (11,20)
      WRITE (12,'(/," EFFECTIVE RATES: ",36X,
     *   " CollRec",6X,"RadRec",7X,"DielRec",6X,"   CX",11X,
     *   " CollIon ",5X,"AutoIon ",5X,"PhotIon")')

      DO KK=NSPMIN,NSPMAX
       PRMIKK=0.D00

       TOTION = 0.D0
       FRACION = 0.D0
       FRACPI = 0.D0
       FRACAI = 0.D0
       TOTREC = 0.D0
       FRACRR = 0.D0
       FRACDR = 0.D0
       FRAC3B = 0.D0
       FRACCX = 0.D0

       RITMP=0.D0 !<--- ion


       DO KL=1,NTOTRM(KK)  ! over the current ion stage

         ROBI(KK,KL) =0.D0
         ROB3B(KK,KL)=0.D0
         ROBRR(KK,KL)=0.D0
         ROBDR(KK,KL)=0.D0

         IF (KK.NE.NSPMAX) THEN
           DO JJ=1,NTOTRM(KK+1)  ! over the NEXT ion stage
             ROBI(KK,KL)=ROBI(KK,KL)+(PROBI(KK,JJ,KL)+PROBPI(KK,JJ,KL))*POP(NMT(KK,KL))
             TOTION = TOTION + (PROBI(KK,JJ,KL)+PROBPI(KK,JJ,KL))*POP(NMT(KK,KL))
             FRACION = FRACION + PROBI(KK,JJ,KL) * POP(NMT(KK,KL))    ! collis ion
             FRACPI = FRACPI + PROBPI(KK,JJ,KL) * POP(NMT(KK,KL))    ! photo ion
             IF (KL.GT.NTRM(KK)) THEN 
               ROBI(KK,KL)=ROBI(KK,KL) + PROBAI(KK,JJ,KL-NTRM(KK))*POP(NMT(KK,KL))
               TOTION = TOTION + PROBAI(KK,JJ,KL-NTRM(KK))*POP(NMT(KK,KL))
               FRACAI = FRACAI  + PROBAI(KK,JJ,KL-NTRM(KK))* POP(NMT(KK,KL))   ! autoion
             ENDIF
           ENDDO
         ENDIF
         IF (KK.NE.NSPMIN) THEN
           DO JJ=1,NTOTRM(KK-1)  ! over the PREVIOUS ion stage
             ROB3B(KK,KL) = ROB3B(KK,KL) + PROB3B(KK-1,KL,JJ)*POP(NMT(KK,KL))
             ROBRR(KK,KL) = ROBRR(KK,KL) + PROBRR(KK-1,KL,JJ)*POP(NMT(KK,KL))

             
             TOTREC = TOTREC + POP(NMT(KK,KL)) *
     *           (PROB3B(KK-1,KL,JJ)+PROBRR(KK-1,KL,JJ))
             FRACRR = FRACRR + POP(NMT(KK,KL)) * PROBRR(KK-1,KL,JJ)
             FRAC3B = FRAC3B + POP(NMT(KK,KL)) * PROB3B(KK-1,KL,JJ)
c --- DR + DC

             IF (NATRM(KK-1).EQ.0) THEN
               TOTREC = TOTREC + PROBDR(KK-1,1)*POP(NMT(KK,KL))
               FRACDR = FRACDR + PROBDR(KK-1,1)*POP(NMT(KK,KL))
             ELSE IF (JJ .GT. NTRM(KK-1)) THEN 
               ROBDR(KK,KL) = ROBDR(KK,KL) + PROBDC(KK-1,KL,JJ-NTRM(KK-1))*POP(NMT(KK,KL))
               TOTREC = TOTREC + PROBDC(KK-1,KL,JJ-NTRM(KK-1))*POP(NMT(KK,KL))
               FRACDR = FRACDR + PROBDC(KK-1,KL,JJ-NTRM(KK-1))*POP(NMT(KK,KL))
             ENDIF
             IF(KL.EQ.1) THEN 
               IF (EXTRA(KK-1,JJ).GT.1.D-20) THEN
                 FRACRR = FRACRR - EXTRA(KK-1,JJ)*POP(NMT(KK,KL))
                 FRACCX = FRACCX + EXTRA(KK-1,JJ)*POP(NMT(KK,KL))
               END IF
             END IF
           ENDDO

         ENDIF


         IF (DABS(POP(NMT(KK,1))) .GT. 1D-50) 
     *     RITMP = RITMP + ROBI(KK,KL)*POP(NMT(KK,KL))/POP(NMT(KK,1))
       ENDDO
       
       TOTREC1 = TOTREC
       TOTION1 = TOTION
       
       IF (TOTREC1.EQ.0.D0) TOTREC1 = 1.D0 ! avoid division by 0
       IF (TOTION1.EQ.0.D0) TOTION1 = 1.D0 ! avoid division by 0
       
       DO KL=1,NTOTRM(KK)
         IDR = 0
         IF (KL .EQ. NTRM(KK). AND .NDIREC.GT.0) IDR = 1
         IF (KL .EQ. 1. AND .NDIREC.LT.0) IDR = 1
         IMI = 0
         IF (KL .EQ. 1) IMI = 1
         WRITE (11,21,ERR=2244) NMT(KK,KL),KK,KL,QNMB(KK,KL),
     *     POP(NMT(KK,KL)),
     *     DEGN(KK,KL)+.001,ENRG(KK,KL),ENRG1(KK,KL),ROBI(KK,KL)/TOTION1,
c     *     PROB2I(KK,KL),PRMIKK*IMI,ROB3B(KK,KL),ROBRR(KK,KL),
     *     0.D0,PRMIKK*IMI,ROB3B(KK,KL)/TOTREC1,ROBRR(KK,KL)/TOTREC1,
     *     ROBDR(KK,KL)/TOTREC1
        ENDDO

       WRITE (12,'(I3," ->",I3,": ",1PE11.4," | ",I3," ->",I3,": ",
     *       1PE11.4, " :: ",4(1PE13.4)," :: ",3(1PE13.4))') 
     *       KK,KK-1,TOTREC/POPT(KK),KK,KK+1,TOTION/POPT(KK),
     *       FRAC3B/POPT(KK),FRACRR/POPT(KK),FRACDR/POPT(KK),FRACCX/POPT(KK),
     *       FRACION/POPT(KK),FRACAI/POPT(KK),FRACPI/POPT(KK)
      ENDDO
  20  FORMAT
     *(' Lvl   Z/No       State           Pop       DEGN         E    ',
     * '       E1',6X,'PROBI',5X,'PROB2I',4X,'PROBMI',4X,'PROB3B',
     *       4X,'PROBRR',4X,'PROBDR')
  21  FORMAT(I5,1X,I2.2,'/',I4.4,2X,A14,1P,2(1X,E9.2),0P,2(1X,F11.4),
     * 6(1X,1PE9.2))


      DEALLOCATE(ROBI,STAT=IFLAG)
        CALL CHDALL('ROBI',IFLAG)
      DEALLOCATE(ROB3B,STAT=IFLAG)
        CALL CHDALL('ROB3B',IFLAG)
      DEALLOCATE(ROBDR,STAT=IFLAG)
        CALL CHDALL('ROBDR',IFLAG)
      DEALLOCATE(ROBRR,STAT=IFLAG)
        CALL CHDALL('ROBRR',IFLAG)


224   CONTINUE

      CALL DENTEMP(POP,NDIM1,ADEN,CHDEN,EDEN,TEV,EDCN,T,
     *             RADIUS,NEXCL,NDDEP,TEV2,PT2,-1)

********************************************************************
***** PRINTOUT INTO FILE "total.dat" ****************
      IF (LOGIPR) GOTO 101

      DO I = 1, NDIM1

        I1  = NM1(I)
        I2  = NM2(I)
        IPP = I2
       
        IF (I2.GT.NTRM(I1)) IPP = I2 - NTRM(I1) + NNTRMS
        IF (IPR.NE.1.AND.IPR.NE.5.AND.(IPR.NE.6.OR.K.NE.NDT).
     *               AND.ITPR(I1,IPP).LT.2) CYCLE
        IDR = 0
        IF (I2.EQ.NTRM(I1)) IDR=1

        POPTI=POPT(I1)
        IF (DABS(POPT(I1)).LT.1.D-300) POPTI=1
        
        AMIN = 0.D0
        DO IV = 1,NDIM1
          AMIN = AMIN + AMAT(I,IV)*POP(IV)
        ENDDO

        AMIN = AMIN - AMAT(I,I)*POP(I)
        
751     FORMAT(A17,I2.2,'/',I4.4,A4,F9.3,A1)

        SSDIF = (AMIN + AMAT(I,I)*POP(I))/(AMIN - AMAT(I,I)*POP(I))

        IF (ITPR(NM1(I),NM2(I)) .NE. 0) THEN 
          IF (K.GT.1.AND.SSDIF .GT. 1.D-2) THEN
            WRITE (*,751) 'Influx > Outflux for ',I1,I2,' by ',
     *            SSDIF*100,'%'
          ELSEIF (K.GT.1.AND.SSDIF .LT. -1.D-2) THEN
            WRITE (*,751) 'Influx < Outflux for ',I1,I2,' by ',
     *            SSDIF*100,'%'
          ENDIF
        ENDIF
        
        WRITE(11,157) I,I1,I2,QNMB(I1,I2),ENRG(I1,I2),
     *    POP(I),POP(I)/POPTI,AMAT(I,I),AMAT(I,I)*POP(I),AMIN,
     *    DABS(AMAT(I,I)*POP(I)/AMIN),
     *    ELEVLO(I),COLEAV(I),TOTRAD(I)

        DO J = 1, NDIM1
          J1 = NM1(J)
          J2 = NM2(J)
          IF (DABS(AMAT(J,I))+DABS(AMAT(I,J)).LT.1D-200) CYCLE
          IF (I.EQ.J) CYCLE

          SELECT CASE (ITPR(I1,IPP))
           CASE(0:2)
             POPI = POP(I)
             POPJ = POP(J)

           CASE(3)
             POPJ = 1.D0
             POPI = 1.D0
          END SELECT

          IF (IPR.EQ.5) THEN
            POPJ = 1.D0
            POPI = 1.D0
          ENDIF
 
       IF (J1-I1) 171,172,173

c---  within the same ion

172    TAUTMP = 0.D0
       IF (I2.GT.J2) THEN 
         IF (ALLOCATED(TAUNUL)) TAUTMP = TAUNUL(I1,NIDX(NTRMS,I2,J2))
         WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' Exc:'',
     *    1PE11.4,36x,''@  Dxc:'',1PE11.4,''  Rad:'',1PE11.4,
     *    ''  Tau:'',1PE11.4, '' Wvl:'',1PE13.6)') 
     *    J,J1,J2,QNMB(J1,J2),PROBEX(I1,I2,J2)*POPJ,
     *    PROBEX(I1,J2,I2)*POPI,PRAD(I1,NIDX(NTRMS,I2,J2))*POPI,TAUTMP,
     *    ((ENRG(I1,I2)-ENRG(I1,J2))*8.06554D0)**(-1)*1D5
       ELSE
         IF (ALLOCATED(TAUNUL)) TAUTMP = TAUNUL(I1,NIDX(NTRMS,J2,I2))
         WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' Dxc:'',
     *    1PE11.4,''  Rad:'',1PE11.4,''  Tau:'',1PE11.4,
     *    2x,''@  Exc:'',1PE11.4)') 
     *    J,J1,J2,QNMB(J1,J2),PROBEX(I1,I2,J2)*POPJ,
     *    PRAD(I1,NIDX(NTRMS,J2,I2))*POPJ,TAUTMP,PROBEX(I1,J2,I2)*POPI
       ENDIF
       GOTO 179

c---  into smaller Z

171    IF (J1+1.EQ.I1) THEN
       IF (J2.EQ.NTRM(J1).AND.I2.EQ.1) THEN
         WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' Ion:'',
     *    1PE11.4,''  PhI:'',1PE11.4,19x
     *    ''@  RaR:'',1PE11.4,''  3bR:'',1PE11.4,
     *    ''  Xtr:'',1PE11.4,
     *    ''  DiR:'',1PE11.4)') J,J1,J2,QNMB(J1,J2),PROBI(J1,I2,J2)*POPJ,
     *    PROBPI(J1,I2,J2)*POPJ,
     *    PROBRR(J1,I2,J2)*POPI,PROB3B(J1,I2,J2)*POPI,EXTRA(J1,J2)*POPI,
     *    PROBDR(J1,1)*POPI
       ELSE IF(J2.GT.NTRM(J1)) THEN
         IF (DABS(PROBAI(J1,I2,J2-NTRM(J1))) .GT. 1.D-300) THEN
           WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' Aut:'',
     *      1PE11.4,36x,
     *      ''@  DiR:'',1PE11.4)') 
     *      J,J1,J2,QNMB(J1,J2),PROBAI(J1,I2,J2-NTRM(J1))*POPJ,
     *      PROBDC(J1,I2,J2-NTRM(J1))*POPI
         ELSE IF (DABS(PROBI(J1,I2,J2)) .GT. 1.D-300) THEN
           WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' Ion:'',
     *    1PE11.4,''  PhI:'',1PE11.4,19x
     *    ''@  RaR:'',
     *    1PE11.4,''  3bR:'',1PE11.4,''  Xtr:'',1PE11.4)') 
     *    J,J1,J2,QNMB(J1,J2),PROBI(J1,I2,J2)*POPJ,PROBPI(J1,I2,J2)*POPJ,
     *    PROBRR(J1,I2,J2)*POPI,PROB3B(J1,I2,J2)*POPI,
     *    EXTRA(J1,J2)*POPI
         END IF
       ELSE IF(I2.EQ.1) THEN
         WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' Ion:'',
     *    1PE11.4,''  PhI:'',1PE11.4,19x
     *    ''@  RaR:'',
     *    1PE11.4,''  3bR:'',1PE11.4,''  Xtr:'',1PE11.4)') 
     *    J,J1,J2,QNMB(J1,J2),PROBI(J1,I2,J2)*POPJ,PROBPI(J1,I2,J2)*POPJ,
     *    PROBRR(J1,I2,J2)*POPI,PROB3B(J1,I2,J2)*POPI,
     *    EXTRA(J1,J2)*POPI
       ELSE 
         WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' Ion:'',
     *    1PE11.4,''  PhI:'',1PE11.4,19x
     *    ''@  RaR:'',1PE11.4,''  3bR:'',1PE11.4)') 
     *    J,J1,J2,QNMB(J1,J2),PROBI(J1,I2,J2)*POPJ,PROBPI(J1,I2,J2)*POPJ,
     *    PROBRR(J1,I2,J2)*POPI,PROB3B(J1,I2,J2)*POPI
       ENDIF
      ELSE 
       IF (I2.EQ.1) THEN
        IF (J1.EQ.I1-2) THEN
           WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' DIn:'',
     *      1PE11.4,36x,''@'')') J,J1,J2,QNMB(J1,J2),
     *      0.
        ELSE IF(J1+2.LT.I1.AND.J2.EQ.1) THEN
           WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' MIn:'',
     *      1PE11.4,36x,''@'')') J,J1,J2,QNMB(J1,J2),0.
        ENDIF
       ENDIF
      ENDIF
        GOTO 179

c---  into higher Z

173   IF (J1-1.EQ.I1) THEN
       IF (J2.EQ.1) THEN
          IF (I2.EQ.NTRM(I1)) THEN
           WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' RaR:'',
     *      1PE11.4,''  3bR:'',1PE11.4,''  DiR:'',1PE11.4,''  @  Ion:'',
     *      1PE11.4,''  PhI:'',1PE11.4)') J,J1,J2,QNMB(J1,J2),PROBRR(I1,J2,I2)*POPJ,
     *      PROB3B(I1,J2,I2)*POPJ,PROBDR(I1,1)*POPJ,
     *      PROBI(I1,J2,I2)*POPI,PROBPI(I1,J2,I2)*POPI
          ELSE IF(I2.GT.NTRM(I1)) THEN
           WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' RaR:'',
     *      1PE11.4,''  3bR:'',1PE11.4,''  Dic:'',1PE11.4,2x,''@  Ion:'',
     *      1PE11.4,''  PhI:'',1PE11.4,''  Aut:'',1PE11.4)') J,J1,J2,QNMB(J1,J2),
     *      PROBRR(I1,J2,I2)*POPJ,PROB3B(I1,J2,I2)*POPJ,
     *      PROBDC(I1,J2,I2-NTRM(I1))*POPJ,PROBI(I1,J2,I2)*POPI,PROBPI(I1,J2,I2)*POPI,
     *      PROBAI(I1,J2,I2-NTRM(I1))*POPI
          ELSE
           WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' RaR:'',
     *      1PE11.4,''  3bR:'',1PE11.4,''  Xtr:'',1PE11.4,
     *      2x,''@  Ion:'',1PE11.4,''  PhI:'',1PE11.4)') 
     *      J,J1,J2,QNMB(J1,J2),PROBRR(I1,J2,I2)*POPJ,
     *      PROB3B(I1,J2,I2)*POPJ,EXTRA(I1,I2)*POPJ,
     *      PROBI(I1,J2,I2)*POPI,PROBPI(I1,J2,I2)*POPI
          ENDIF
       ELSE IF(I2.GT.NTRM(I1)) THEN
         WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' RaR:'',
     *    1PE11.4,''  3bR:'',1PE11.4,''  Dic:'',1PE11.4,2x,''@  Ion:'',
     *    1PE11.4,''  PhI:'',1PE11.4,''  Aut:'',1PE11.4)') J,J1,J2,QNMB(J1,J2),
     *    PROBRR(I1,J2,I2)*POPJ,PROB3B(I1,J2,I2)*POPJ,
     *    PROBDC(I1,J2,I2-NTRM(I1))*POPJ,PROBI(I1,J2,I2)*POPI,PROBPI(I1,J2,I2)*POPI,
     *    PROBAI(I1,J2,I2-NTRM(I1))*POPI
       ELSE 
        WRITE (11,'(I5,1X,"(",I2.2,"/",I4.4,")",1X,A14,'' RaR:'',
     *   1PE11.4,''  3bR:'',1PE11.4,''  Xtr:'',1PE11.4,2x,
     *   ''@  Ion:'',1PE11.4,''  PhI:'',1PE11.4)') J,J1,J2,
     *   QNMB(J1,J2),PROBRR(I1,J2,I2)*POPJ,
     *   PROB3B(I1,J2,I2)*POPJ, 0.D0, PROBI(I1,J2,I2)*POPI,PROBPI(I1,J2,I2)*POPI ! here CX only from the next ground state, therefore 0
       ENDIF
      ENDIF 



179   CONTINUE
      
       
        ENDDO
      ENDDO
 157  FORMAT(/,'  I     Z/#      Conf   State      Energy      Pop',
     * '       Pop/Ion       A         Outflux     Influx      Out/Inf',
     * '     ELoss      CollDep     TotRad',
     * /,I4,1X,'(',I2.2,'/',I4.4,')',1X,A14,2X,F10.4,9(1X,1PE11.4),/)
 160  FORMAT (I4,1X,F9.4,1X,I3,1X,F9.4,1P,5(1x,E10.3))

101   CONTINUE

*** deallocate some arrays

      DEALLOCATE(PROBDC,STAT=IFLAG)
        CALL CHDALL('PROBDC',IFLAG)
      DEALLOCATE(PROBAI,STAT=IFLAG)
        CALL CHDALL('PROBAI',IFLAG)
      DEALLOCATE(COLEAV,STAT=IFLAG)
        CALL CHDALL('COLEAV',IFLAG)
      DEALLOCATE(TOTRAD,STAT=IFLAG)
        CALL CHDALL('TOTRAD',IFLAG)

      IF(K.EQ.NDT) CLOSE(11,STATUS='KEEP')

      IF (NCROSS.EQ.5) STOP ' done with NCROSS=5'


*****************************************************************
*** Spectrum at every NSPECTth step ***

      IF(NSPECT.GE.1) THEN
        IF ( K.EQ.NDT  .OR. 
     *    NSPECT.EQ.99 .OR.
     *   (NSPECT.GE.2 .AND. K.EQ.(K/NSPECT)*NSPECT)
     *   ) THEN
          IF (NOSPCT.GT.0) THEN
            WRITE (FNAME1,114) TEND,'.spc'
            WRITE (FNAME2,114) TEND,'.spe'
            PRINT *
            PRINT *,' ++++++ Making spectrum file ',FNAME1,'...'
            PRINT *
            OPEN (16,FILE=FNAME1)
            OPEN (17,FILE=FNAME2)
          ENDIF
          CALL SATSP(0,'',ISPCTR,ITOTLN)
          IF (NOSPCT.GT.0) THEN 
            CLOSE (16)
            CLOSE (17)
          END IF
        ENDIF
      ENDIF
      
114   FORMAT (1PE14.8,a4)

*** Continuum at every IFBSPR-th step ***
c      print*,' --- IFBSPR ',IFBSPR
      IF (IFBSPR.GE.1 
     *   .AND.
     *   (IFBSPR.EQ.99 .OR. K.EQ.NDT .OR.
     *   (IFBSPR.GE.2.AND.K.EQ.(K/IFBSPR)*IFBSPR))
     *  ) THEN
      
        WRITE (FNAME2,114) TEND,'.fbs' 
        OPEN (27,FILE=FNAME2)
        EFFION1 = 0.D0
        IF (IEFFI.EQ.0) THEN
          EFFION1 = ADEN
        ELSE
          EFFION1 = EDEN/ZMEAN
        ENDIF
c        print*,' 55555 ',IEFFI
c        print*,'EFFION1: ',EFFION1,EDEN,ADEN,ZMEAN,IEFFI

*** original SVFRR etc are mutiplied by the correct calculated populations and effective N_i

        DO KFBC = NSPMIN+1,NSPMAX
          DO KFBC1 = 1,NTOTRM(KFBC)
            DO KFB1 = 0,IFBPNT
              FBSPCT(KFB1) = FBSPCT(KFB1) + FBZ(NMT(KFBC,KFBC1),KFB1) * EFFION1 * POP(NMT(KFBC,KFBC1))
            ENDDO
          ENDDO
        ENDDO

        DO KFB1 = 0,IFBPNT
          FBENRG = FBELOW + DFBENR*KFB1
          WRITE (27,'(3(5X,E15.8E3))') FBENRG,FBSPCT(KFB1),
     *     32.D0/3.D0*DSQRT(PI/3.D0)*7.94D-26*2.998D10*DSQRT(RY/TEV)*
     *     Z2MEAN*EFFION1*EDEN*DEXP(-FBENRG/TEV)*1.602D-19 * 2.D0     ! J/s/cm3/eV, 2 is averaged Biberman factor (very approximate)
        ENDDO

        CLOSE (27,STATUS='KEEP')
      
      ENDIF

      IF(ICOMP.EQ.0) GOTO 728

*** Output for a given time      
      IF (K.EQ.(K/ICOMP)*ICOMP) 
     *  CALL TIMEPR(TEND,NDIM1,POP,POPST,POPLTE,POPCE)

728   WRITE(13,318) TEND,(POP(nmt(jy,1)),jy=NSPMIN,NSPMAX)

      IF (IADENZ.EQ.0) THEN
        ADEN1Z = ADEN
        ADEN2Z = 1.D0
      ELSE IF (IADENZ.EQ.1) THEN
        ADEN1Z = EDEN/ZMEAN
        ADEN2Z = EDEN/ZMEAN
      ENDIF


c      WRITE (17,'(1pE14.7,$)') TEND
      WRITE (18,'(1pE14.7,$)') TEND
      
      ISELFN = 0
      
c      COLEAV = 0.D0
      ELOSS  = 0.D0
      ELOSST = 0.D0
      ELEVLO = 0.D0
      RLOSS  = 0.D0
      RLOSST = 0.D0
      RRLOST = 0.D0
      THRTWO = 1.5D0

      
      DO L1 = NSPMIN,NSPMAX
        DO L2 = 1,NTOTRM(L1)
          L3 = L2
          IF (L2.GT.NTRM(L1)) L3 = NNTRMS+L2-NTRM(L1)

**** calculate losses
          IF (L1.EQ.NSPMAX) GOTO 166
          DO M21 = 1,NTOTRM(L1+1)

            UIL = ENRG1(L1,L2) + ENRG(L1+1,M21)

            IF (IL.GT.NTRM(L1)) 
     *         UIL = ENRG1(L1,1) + ENRG(L1+1,M21) - ENRG(L1,M21)

            TMP1 = 1.6022D-12*(UIL+THRTWO*TEV)*EFFION*
     *         (PROBI(L1,M21,L2)*POP(NMT(L1,L2))-
     *          PROB3B(L1,M21,L2)*POP(NMT(L1+1,M21)))
            ELEVLO(NMT(L1,L2)) = ELEVLO(NMT(L1,L2)) + TMP1
            ELOSS(L1) = ELOSS(L1) + TMP1
* radiative recombination losses
            IF (M21.NE.1) CYCLE
            RRLOST = RRLOST + 1.6022D-12*(UIL+THRTWO*TEV)*
     *        PROBRR(L1,M21,L2)*EFFION*POP(NMT(L1+1,1))
          ENDDO
166       CONTINUE

          DO L22 = L2+1,NTOTRM(L1)
            DELE = ENRG(L1,L22)-ENRG(L1,L2)
            TMP1 = DELE*EFFION*1.6022D-12*
     *             (PROBEX(L1,L22,L2)*POP(NMT(L1,L2))-
     *              PROBEX(L1,L2,L22)*POP(NMT(L1,L22)))
            ELEVLO(NMT(L1,L2)) = ELEVLO(NMT(L1,L2)) + TMP1
            ELOSS(L1) = ELOSS(L1) + TMP1
            RLOSS(L1) = RLOSS(L1) + 1.6022D-12*DELE*PRAD(L1,NIDX(NTRMS,L22,L2))*
     *        POP(NMT(L1,L22))*EFFION
            
          ENDDO

          IF (ITPR(L1,L3).EQ.0) CYCLE

          ISELFN = 1
          NFILE = NFILEV(L1,L3)
          PSTFCT = POPST(NMT(L1,L2))
          IF (DABS(PSTFCT).LT.1.D-300) PSTFCT = 1.D299

*** write to 'levelspd.dat' and 'levelspp.dat' ***

c          WRITE (17,'(2x,1pE14.6E3,$)') 
c     *       POP(NMT(L1,L2))*ADEN2Z/DEGN(L1,L2)
          WRITE (18,'(2x,1pE14.6E3,$)') POP(NMT(L1,L2))*ADEN2Z

          WRITE (NFILE,317) TEND,POP(NMT(L1,L2)),
     *     POP(NMT(L1,L2))/PSTFCT,
     *     POP(NMT(L1,L2))/POPT(L1),
     *     POP(NMT(L1,L2))*ADEN1Z/DEGN(L1,L2),
     *     POP(NMT(L1,L2))/POPT(L1)/DEGN(L1,L2),
     *     POPCE(L1,L2),POPLTE(L1,L2),POPST(NMT(L1,L2)),
     *     ELEVLO(NMT(L1,L2))

          IF (NOPAC.NE.0) THEN
            DO L5=1,L2-1
              WRITE (NFILE,'(2X,1PE14.7,$)') TAUNUL(L1,NIDX(NTRMS,L2,L5))
            ENDDO
          ENDIF

          WRITE (NFILE,'(1x)')

        ENDDO

        RLOSST = RLOSST + RLOSS(L1)
        ELOSST = ELOSST + ELOSS(L1)

      ENDDO

      IF (NOPAC.NE.0) THEN 
        DEALLOCATE(TAUNUL,STAT=IFLAG)
        CALL CHDALL('TAUNUL',IFLAG)
      ENDIF


c      WRITE (17,'(1x)')    
      WRITE (18,'(1x)')    
      IF (DABS(TOT-1.D0).GT.1.d-8) PRINT *,' --> TOT != 1!!! <- TOT = ',
     *  TOT
      WRITE (*,'(/,A)') ' =========== IONIZATION DISTRIBUTION ============ '
      WRITE (*,3181) 'Time',(jy,jy=NSPMIN,NSPMAX)
      WRITE (*,318) TEND,(POPT(jy),jy=NSPMIN,NSPMAX) !,TOT
      WRITE (*,*) 

      WRITE (14,318) TEND,(POPT(jy),jy=NSPMIN,NSPMAX) !,TOT
      WRITE (23,319) TEND,(ELOSS(jy),RLOSS(jy),jy=NSPMIN,NSPMAX) !,TOT

***** DEBUG:  Deviation from STEADY STATE    *************
c        IF (NDEBUG.EQ.1) THEN
c          DO KV = 1,NDIM1
c            P13 = 0.D0
c            DO KX = 1,NDIM1
c              P13 = P13 + AMAT(KV,KX)*POP(KX)
c            ENDDO
c          ENDDO
c          PRINT *,'Deviation from CRE: ',P13
c        ENDIF


c --- in order to accelerate steady-state convergence
c --- let's modify the time step

        IF (NCROSS.EQ.4.AND.K.GT.1) THEN
          DT = 10.D0**(NINT(DLOG(1D13/EDEN)/DLOG(10.D0)))
          PRINT *
          PRINT '(A,1PE9.2,A)', '  ## New time step =',DT,' s'
        ENDIF

      DEALLOCATE(PROBI,STAT=IFLAG)
        CALL CHDALL('PROBI',IFLAG)
      DEALLOCATE(PROB3B,STAT=IFLAG)
        CALL CHDALL('PROB3B',IFLAG)

c      IF (LASER.OR.PLANCK.GT.1.D-20) THEN
        DEALLOCATE(PROBPI,STAT=IFLAG)
          CALL CHDALL('PROBPI',IFLAG)
c      ENDIF

**** calculate deviation from the STEADY STATE
**** as SUM(POP/POPST)/NDIM1

      DEVST = 0.D0
      DO KV = 1,NDIM1
        IF (DABS(POPST(KV)).LT.1.D-300) THEN
c          PRINT*, 'DEVST: POPST = 0 for ',NM1(KV),NM2(KV)
        ENDIF
        DEVST = DEVST + POP(KV)/POPST(KV)
      ENDDO
      PRINT '(A,1PE11.4)',' --- Deviation from SS = ',DEVST/NDIM1
      WRITE (12,'(A,1PE11.4)') ' --- Deviation from SS = ',DEVST/NDIM1
      IF (K.GT.20.AND.DABS(1.D0-DEVST).LT.0.001*FDEVSS) THEN 
        PRINT *,' --- Exiting the main loop...'
        EXIT ! only after 20th step
      ENDIF

      ENDDO

c restore the TEV2 and TEV232 values      

      IF(PT2.LT.1.D-10) THEN
        TEV2   = TEV2O           
        TEV232 = TEV2O**1.5D0  
      ENDIF 


*************     End of main DO-loop     ******************
************************************************************

      CALL DO_TIME('Finished QUASI main loop at',0)

      IF (NOPAC.GT.0) THEN 
        DEALLOCATE(OLDAMT,STAT=IFLAG)
        CALL CHDALL('OLDAMT',IFLAG)
      ENDIF

      SELECT CASE (NDDEP)
       CASE(0)
        TEV  = TEA+TEB*T+TEC*T*T
        ADEN = DENA+DENB*T+DENC*T*T
        EDCN = EDENA+EDENB*T+EDENC*T*T

       CASE(1)
        TEV  = TEA+TEB*T+TEC*T*T
        ADEN = DENA/(DENB+DENC*T+DEND*T*T)
        EDCN = EDENA/(EDENB+EDENC*T+EDEND*T*T)

       CASE(2:5)
        TEV  = TEMPDP(NDT+1)
        ADEN = DENIDP(NDT+1)
        EDCN = DENEDP(NDT+1)
        BP   = PCBEAM(NDT+1)

      END SELECT


167   DO K1 = NSPMIN,NSPMAX
        DO K2 = 1,NTRMS
          IF (ITPR(K1,K2).NE.0) CLOSE (NFILEV(K1,K2))
        ENDDO
      ENDDO

*** ATTENTION: number 100 in the following format  corresponds to ***
***            NION=48                                           ***
317   format (1pE14.7,9(2x,1pE14.6E3),$)
318   format (1pE14.7,100(2x,1pE14.6E3))
3181  format (A14,100(8x,I2,6x))
319   format (1pE14.7,100(3x,1pE11.3E3,2x))

      CLOSE (88,STATUS='KEEP')
      CLOSE (13,STATUS='KEEP')
      CLOSE (14,STATUS='KEEP')
      CLOSE (23,STATUS='KEEP')

c write ion populations in a column format at the last step

      OPEN (23,FILE='fniontot.dat')
      WRITE (23,*) '#  ',ELEM,' T:',TEV,' N:',EDEN
      DO JK = NSPMIN,NSPMAX
        WRITE (23,'(I4,2X,1PE14.6E3)') JK,POPT(JK)
      ENDDO
      CLOSE (23,STATUS='KEEP')

      CALL DENTEMP(POP,NDIM1,ADEN,CHDEN,EDEN,TEV,EDCN,T,
     *             RADIUS,NEXCL,NDDEP,TEV2,PT2,-1)
      

      CLOSE (15,STATUS='KEEP')
      
      IF (ISELFN.EQ.0) THEN
c        CLOSE (17,STATUS='DELETE')
        CLOSE (18,STATUS='DELETE')
      ELSE
c        CLOSE (17,STATUS='KEEP')
        CLOSE (18,STATUS='KEEP')
      ENDIF

      CALL DO_TIME('Calling final LTE at',0)
      CALL LTE(POPLTE,POP)
      CALL DO_TIME('Calling final COR at',0)
      CALL COR(POPCE)
c      print*,NMINPOP,NMNPOP1,'=+=+'
      IF (NCROSS.NE.2.AND.NCROSS.NE.6) THEN
          CALL DO_TIME('Calling final STEADY at',0)
          CALL STEADY(NDIM1,POPST,NMINPOP)
      ENDIF
c      CALL DO_TIME('Calling final STEADY1',0)
c      CALL STEADY(NDIM1,POPST1,NMNPOP1)


c --- final output of ion populations

      CALL FCSD(NSPMIN,NSPMAX,POPT,TEV,EDEN)

c --- final output into ltecorst.dat ---

      OPEN (27,FILE='ltecorst.dat')
      WRITE(27,'("#   No  Z No   ",6X,"Pop",9X,"LTE",7X,"Pop/LTE",
     *  6X,"Corona",5X,"Pop/Cor",5X," CRE  ",5X,
c     *  "CRE1/CRE",5X,
     *  "Pop/CRE",
     *  5X,"CRE/LTE")')

      ALLOCATE(POPMAR(NTRMS),STAT=IFLAG)
        CALL CHALL('POPMAR',IFLAG)


      TOTLTE = 0.D0
      TOTCE  = 0.D0
      TOTST  = 0.D0
      TOT    = 0.D0
      POPMAR = 0.D0

      DO KIT=1,NDIM1
        TOTLTE = TOTLTE + POPLTE(NM1(KIT),NM2(KIT))
        TOTCE  = TOTCE + POPCE(NM1(KIT),NM2(KIT))
        TOTST  = TOTST + POPST(KIT)
        TOT    = TOT + POP(KIT)

c --- calculate n-populations for Sasha Marchuk

        if (NM1(KIT).eq.nucch) POPMAR(NI(NM1(KIT),NM2(KIT))) =
     *      POPMAR(NI(NM1(KIT),NM2(KIT))) + POP(KIT)
        
        IF (DABS(POPCE(NM1(KIT),NM2(KIT))).LT.1.D-200) THEN
          POPCE1 = 9.999D99                             !just to avoid divide by zero
        ELSE
          POPCE1 = POP(KIT)/POPCE(NM1(KIT),NM2(KIT))
        ENDIF
        
        WRITE(27,'(I5,2H  ,I2.2,1H ,I4.4,1H ,9(2X,1PE10.3))')
     *    KIT,NM1(KIT),NM2(KIT),POP(KIT),POPLTE(NM1(KIT),NM2(KIT)),
     *    POP(KIT)/POPLTE(NM1(KIT),NM2(KIT)),POPCE(NM1(KIT),NM2(KIT)),
     *    POPCE1,POPST(KIT),
c     *    POPST1(KIT)/POPST(KIT),
     *    POP(KIT)/POPST(KIT),
     *    POPST(KIT)/POPLTE(NM1(KIT),NM2(KIT))
      ENDDO

      WRITE (27,'(/,"# Total:",6X,2(2X,1PE10.3),2(14X,1PE10.3))') 
     *  TOT,TOTLTE,TOTCE,TOTST
      CLOSE (27,STATUS='KEEP')
       
**** output of the RR and brehmstrahlung continuum spectrum ****

c      IF (IFBSPR.GE.1.AND.(K.EQ.(K/IFBSPR)*IFBSPR.OR.K.EQ.NDT)) THEN
      
c        OPEN (27,FILE='fbintens.dat')
c        IF (IEFFI.EQ.0) THEN
c          EFFION1 = ADEN
c        ELSE
c          EFFION1 = EDEN/ZMEAN
c        ENDIF

c        DO KFB1 = 0,IFBPNT
c          FBENRG = FBELOW + DFBENR*KFB1
c          WRITE (27,'3(5X,E15.8)') FBENRG,FBSPCT(KFB1),
c     *     32.D0/3.D0*DSQRT(PI/3.D0)*7.94D-26*2.998D10*DSQRT(RY/TEV)*
c     *     ZMEAN**2*EFFION1*EDEN*DEXP(-FBENRG/TEV)*1.602D-12

c        ENDDO

c        CLOSE (27,STATUS='KEEP')
      
c        DEALLOCATE (FBSPCT)

c      ENDIF

c --- n-distribution
      IF (NSPMAX.EQ.NUCCH+1) THEN
       open (27,file='ndist.dat')
      
       DO knd = 1,NI(NUCCH,NTRM(NUCCH))
         write (27,'(I5,3X,1PE13.4)') knd,POPMAR(knd)
       ENDDO

       close (27)
      ENDIF

      DEALLOCATE(POPMAR,STAT=IFLAG)
       CALL CHDALL('POPMAR',IFLAG)

c --- output of Ar XVIII non-high-n populations for O.Marchuk split into n shells
      IF (NUCCH.EQ.18.AND.NELMAX.EQ.ZI) THEN
        OPEN (27,file='marpop.dat')
        NOLD = 1
        DO KND = 1,NTRM(NUCCH)
          IF (NOLD.NE.NI(NUCCH,KND)) THEN
            NOLD = NI(NUCCH,KND)
            WRITE (27,*)
            WRITE (27,*) '# n=',NOLD
          ENDIF
          WRITE (27,'(I5,3X,1PE11.3)') KND,POP(NMT(NUCCH,KND))
        ENDDO
        CLOSE (27)
      ENDIF

c --- deallocate free-bound spectrum array
      IF (IFBSPR.GE.1) THEN 
        DEALLOCATE (FBSPCT,STAT=IFLAG)
        CALL CHDALL('FBSPCT',IFLAG)
        DEALLOCATE (FBZ,STAT=IFLAG)
        CALL CHDALL('FBZ',IFLAG)
      ENDIF


      RETURN

2244  STOP 'ERROR in QUASI: Write to total.dat -- maybe quota?..'     
2245  STOP 'ERROR in QUASI: reading excit.bin'     
2247  STOP 'ERROR in QUASI: reading bcfp.bin'     
2251  STOP 'ERROR in QUASI: reading rrec.bin'     
2237  STOP 'ERROR in QUASI: reading ms.inp'     
      END
