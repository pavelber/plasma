**********************************************************
*                        N O M A D                       /*
*               Collisional-Radiative Code               /*
*                   Plasma Laboratory                    /*
*               Weizmann Institute of Science            /*
*                    Rehovot, Israel                     /*
* Yuri V. Ralchenko, V.A.Bernshtam, V.Fisher, Y.Maron    /*
*                    1993-..                             /*
*                                                        /*
*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*


      PROGRAM NOMAD

**** calls the main subroutine QUASI

      IMPLICIT REAL*8 (A-H,O-Z)
      CHARACTER FNAME*11,QNMB*14,QNMB0*14,QNMBTM*14,ELEM*2,ANSW
      LOGICAL*4 LEXIST
      LOGICAL LASER
      REAL SECOND
      REAL*4 DEGN0,TIME,PION
      INTEGER ZI

      INCLUDE 'param.inc'

      DIMENSION NTRM(NIMIN:NIMAX),NM1(NDIM),NM2(NDIM),
     * NMT(NIMIN:NIMAX,NTRMS),NI(NIMIN:NIMAX,NTRMS),
     * NTRM0(NIMIN:NIMAX),NATRM(NIMIN:NIMAX),NTOTRM(NIMIN:NIMAX)
      DIMENSION ENRG0(NIMIN:NIMAX,NTRMS),QNMB0(NIMIN:NIMAX,NTRMS)
     * ,DEGN0(NIMIN:NIMAX,NTRMS)
     * ,KSI0(NIMIN:NIMAX,NTRMS),KSIN0(NIMIN:NIMAX,NTRMS)
     *,NI0(NIMIN:NIMAX,NTRMS)

      COMMON /DATA0/ ENRG0,DEGN0,KSI0,KSIN0
     *              ,NI0,QNMB0
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /DMNSN/NDIM1
      COMMON /LAGGR/ LAGGR(NIMIN:NIMAX),NCONTL
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /TDPAR/ TEA,TEB,TEC,DENA,DENB,DENC,DEND,EDENA,EDENB,EDENC
     * ,EDEND,BCA,BCB,BCC,BPA,BPB,BPC,BFWA,BFWB,BFWC
     * ,TEV2A,TEV2B,TEV2C,PT2A,PT2B,PT2C
      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NAG/NAGGROUT,NAGNAG(NIMIN:NIMAX)
      COMMON /NINP/TINI,DT,NAGGOUT,ndt,NCROSS,NDDEP,NDIREC,NMNPP,NOPAC
     * ,NSPECT,NSPZ,NEED
      COMMON /SCALE/ DSCL,SCL /SOURCE/ SRCAMP,TIMEND,ISOURC,ISRCLV
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /PI/ PION(NIMIN:NIMAX),QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /EXTDEP/ TIMEDP(NPI),TEMPDP(NPI),DENIDP(NPI),DENEDP(NPI)
     *  ,PCBEAM(NPI),CNBEAM(NPI),FWBEAM(NPI),RADIDP(NPI),XTR(NPI)
      COMMON /EFFTMP/EFFTMP,EFFRAD,GAMINS,NOSPCT,IPROWD,NEXCL,ILNSPL
      COMMON /MAINQU/ NFILEV(NIMIN:NIMAX,NTRMS)
      COMMON /ELEM/ ELEM
      COMMON /EXTINP/ EXTINP(NEXTIN,5), ALASER(NEXTIN,0:8), NEXTRN, 
     *    NLASTR, LASER
      COMMON /PLANCK/ PLANCK,TEMPLN
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /QONLY/ FDEVSS 
      COMMON /FBSPCT/ FBEUPP,FBELOW,IFBSPR,IFBPNT,IEFFI
      COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
 



c      SECOND = 0.0
c      SECOND = SECNDS(SECOND)
      CALL CPU_TIME(TIME)
*****************************************************************
      PRINT *,"******************************"
      PRINT *,"* Collisional-Radiative Code *"
      PRINT *,"*         N O M A D          *"
      PRINT *,"******************************"


**** Some constants

      RY = 13.6057D0 ! eV
      ALPHA = 1.D0/137.036002D0
      PI = 3.141592654D0
      A0 = 5.291772D-9 ! cm
*** Kramers coefficient for photoionization etc.
      COKRA = 2**6/3.D0/DSQRT(3.D0)*PI*A0**2*ALPHA

**** READING BASIC INPUT INFORMATION ****
      OPEN (12,FILE='inform.dat')

      CALL READIN

c      SMX=1.D-10    !<------------- max cross section (second)
      NTRM=NTRM0

**** ALL OUTPUT FILE NAMES ARE COMPOSED OF lower case letters ****
**** AND HAVE EXTENSION '.dat'                                ****

        IF (NSPECT.NE.0) THEN 
          OPEN (26,FILE='intint.dat')
          WRITE (26,'(A,$)') '#     Time      '
        ENDIF

        OPEN (11,FILE='total.dat')
        OPEN (13,FILE='groundpp.dat')
        OPEN (14,FILE='iontotpp.dat')
        OPEN (15,FILE='param.dat')
c        OPEN (17,FILE='levelspd.dat')
        OPEN (18,FILE='levelspp.dat')
        OPEN (23,FILE='losses.dat')

        WRITE (15,'("#",4X,"Time",13X,"TeV",6X,"Iden",9X,"Eden",9X,"Z",
     *    6X,"StDev",4X,"Skewn",6X,"Radius",6X,"RadLosses",4X,"EleLosses",5X,
     *      "RRLosses",5X,"BCen/T2",6X,"BFWidth",6X,"BT2Part")')
        WRITE (14,'(a,100(5X,A2,A1,I2.2,6X))') "#   Time       ",
     *    (ELEM,'_',NP1, NP1=NSPMIN,NSPMAX)
        WRITE (23,'(a,100(2(5X,A3,I2.2,6X)))') "#   Time       ",
     *    ('el_',NP1,'rl_',NP1, NP1=NSPMIN,NSPMAX)
        WRITE (13,'(a,100(4X,A2,A2,A1,I2.2,5X))') "#   Time       ",
     *    ('gs',ELEM,'_',NP1, NP1=NSPMIN,NSPMAX)

        SELECT CASE (NDDEP)

        CASE (0)
          TEV  = TEA
          ADEN = DENA
          TEV2 = TEV2A
          PT2  = PT2A
          BC   = BCA
          BFW  = BFWA
          BP   = BPA

        CASE (1)
          TEV  = TEA
          ADEN = DENA/DENB
          TEV2 = TEV2A
          PT2  = PT2A
          BC   = BCA
          BFW  = BFWA
          BP   = BPA

        CASE (2:3)
          TEV  = TEMPDP(1)
          ADEN = DENIDP(1)
          EDCN = DENEDP(1)
          BC   = CNBEAM(1)
          BFW  = FWBEAM(1)
          BP   = PCBEAM(1)

        CASE (4:5)
          TEV  = TEMPDP(1)
          ADEN = DENIDP(1)
          EDCN = DENEDP(1)
          TEV2 = CNBEAM(1)
          PT2  = PCBEAM(1)

        END SELECT


        TEV32=TEV**1.5D0

        IF (NCROSS.GE.2) THEN
          PRINT '(/,a,$)', ' === Initial COMPOSITION: '
          IF (NCROSS.EQ.2.OR.NCROSS.EQ.4.OR.NCROSS.EQ.6) THEN
            PRINT '(a,i1,a)','CRE (',NCROSS,')'
          ELSE IF (NCROSS.EQ.3) THEN
            PRINT *,'LTE'
          ENDIF
          PRINT *
        ENDIF

       IF (FDEVSS.NE.0) PRINT *,'=== SS Dev limit: ',0.1*FDEVSS
       IF (NDEBUG.NE.0) PRINT *,'=== Debugging with NDEBUG=',NDEBUG
       IF (NDEBUG.EQ.5) PRINT *,'=== Reducing IP lowering by a factor of 10'
       IF (NDEBUG.EQ.8) PRINT *,'=== Adding protons (for MCF) ==='
       IF (NDEBUG.EQ.1) OPEN (3,FILE='debug')
       IF (NDDEP.GE.2) THEN
         PRINT '('' *********************************************'')'
         PRINT '('' ** T(t) and N(t) taken from file PARAM.INP **'')'
         PRINT '('' *********************************************'',/ )'
       ENDIF



      IF (NEED.EQ.2.OR.NEED.EQ.3) PRINT '(/,A,/)',' === A-matrix will be printed'
      

**** SCREEN + 'inform.dat' OUTPUT ****************************************

      IF (NOPAC.NE.0) THEN 
        PRINT '(a,1PE9.2,a,1PE9.2,a,/)',
     *   ' === Opacity INCLUDED:      RADIUS = ',RADIUS*10,' mm, LENGTH = ',
     *   RADIUS*10*EFFRAD,' mm'
        IF (NOPAC.EQ.2) PRINT *,'=== Ion density is calculated from electron density'
      ENDIF

      IF(NCONTL.EQ.9) PRINT *,'=== IP Lowerinf is excluded ---'

**** setting final time

      TIMEND = TINI + DT*NDT
      IF(NDDEP .GE. 2) TIMEND = TIMEDP(NDT+1)

      IF (ISOURC.EQ.1) THEN
        PRINT *,' CONSTANT source (linear amount) for Zsp=',
     *   ISRCLV,' with derivative =',SRCAMP, 'sec-1'
      ELSE IF (ISOURC .EQ. 2) THEN
        PRINT *,' LINEAR source (parabolic amount) for Zsp=',
     *   ISRCLV,' with maximum =',SRCAMP
      ELSE IF (ISOURC .EQ. 3) THEN
        PRINT *,' PARABOLIC source (cubic amount) for Zsp=',
     *   ISRCLV,' with coefficient =',SRCAMP
      ELSE IF (ISOURC .EQ. 4) THEN
        PRINT *,' QUADRATIC source (cubic amount) for Zsp=',
     *   ISRCLV,' with coefficient =',SRCAMP
      ENDIF

      IF (ADEN.EQ.0.D0) PRINT*,'---$$$$--- ATTENTION! ',
     *     'Ion density ADEN = 0 !!!'

      PRINT '(A)','******************************'
      PRINT 15, TEV,ADEN,EDEN,ndt,dt,TINI,TIMEND,SCL
      PRINT '(A)','******************************'
      WRITE (12,15) TEV,ADEN,EDEN,ndt,dt,TINI,TIMEND,SCL

      PRINT '(A,I2)','PRINTOUT: IPR =',IPR
      IF (EFFTMP .GT. 1.D-10) PRINT '(a,f5.1)',' === EFFTMP =',EFFTMP
      IF (DABS(EFFRAD) .GT. 1.D-10) PRINT'(a,f5.1)' ,' === EFFRAD =',EFFRAD

      IF (NSPECT.NE.0) THEN 
         IF (NSPZ.NE.0) PRINT *,'=== Spectrum generated for ions ==='
         IF (IPROWD .NE. 0) PRINT *,'=== Profile width: ',IPROWD,' * GAMMAs'
      ENDIF

      IF (NDEBUG.EQ.-3) PRINT *,'=== IONIZATION from autoionizing states excluded'
      IF (NDEBUG.EQ.4) THEN
*** call random number seed
        CALL R_SEED(k)
        PRINT *,' -------------------------------------------------'
        PRINT *,' ------> RANDOM NUMBER generator turned ON <------'
        PRINT *,' -------------------------------------------------'
        PRINT *
        CALL R_SEED(k)
      ENDIF


      IF (LASER) THEN
        DO KLA = 1,NLASTR
          IF (ALASER(KLA,1).EQ.0.D0) EXIT
          PRINT '(a,F4.0,F4.0,a,F4.0,E10.3,2x,F10.4,2x,F10.4)',
     *      ' === Laser Pumping added for ',
     *      ALASER(KLA,1),ALASER(KLA,2),
     *      ' -> ',ALASER(KLA,3),ALASER(KLA,4),ALASER(KLA,5),ALASER(KLA,6)
        ENDDO
      ENDIF

*** Planck field added
      IF (PLANCK.GT.1.D-20) 
     *  PRINT '(a,f6.1,a,f7.5)',
     *  ' === Grey radiation field added with T = ',
     *    TEMPLN,' eV and field/Planck ratio = ',PLANCK

*** Different ionization model
      IF (IION.EQ.1) THEN
        PRINT *,'IION=1: Bernshtam et al ionization'
      ELSE IF (IION.EQ.2) THEN
        PRINT *,'IION=2: Lotz ionization'
      ENDIF

*** Second Maxwellian added
      IF (PT2 .GT. 1.D0.AND.NDDEP.NE.5) STOP 'PT2 is larger than 1'
      IF (PT2 .GT. 1.D-10) THEN
        PRINT 25, TEV2,PT2
        WRITE (12,25) TEV2,PT2
      ENDIF

*** Beam added
      IF (DABS(BP) .GT. 1.D0) STOP 'BP is larger than 1'
      IF (BP .GT. 1.D-10) THEN
        PRINT 26, BC,BFW,BP
        WRITE (12,26) BC,BFW,BP
      ELSEIF (BP .LT. -1.D-10) THEN
        PRINT 27, BC,BFW,DABS(BP)
        WRITE (12,27) BC,BFW,DABS(BP)
      ENDIF

*** Checking whether some atomic processes are to be removed
      SELECT CASE(IREC)

       CASE (1)
      PRINT '(/,'' ---> No Radiative Recombination <---'',/)'
      WRITE (12,'('' ---> No Radiative Recombination <---'')')

       CASE (2)
      PRINT '(/,'' ---> No 3-Body Recombination <---'',/)'
      WRITE(12,'('' ---> No 3-Body Recombination <---'')')

       CASE (3)
      PRINT '(/,'' ---> No Dielectronic Recombination <---'',/)'
      WRITE(12,'('' ---> No Dielectronic Recombination <---'')')

       CASE (4)
      PRINT '(/,'' ---> No Rad and 3-Body Recombination <---'',/)'
      WRITE(12,'('' ---> No Rad and 3-Body Recombination <---'')')

       CASE (5)
      PRINT '(/,'' ---> No Rad and Dielectr Recombination <---'',/)'
      WRITE(12,'('' ---> No Rad and Dielectr Recombination <---'')')

       CASE (6)
      PRINT '(/,'' ---> No 3-Body and Dielectr Recombination <---'',/)'
      WRITE(12,'('' ---> No 3-Body and Dielectr Recombination <---'')')

       CASE (7)
      PRINT'(/,'' ---> No Rad and Diel Recomb AND Rad Trans <---'',/)'
      WRITE(12,'('' ---> No Rad and Diel Recomb AND Rad Trans <---'')')

       CASE (8)
      PRINT'(/,'' ---> No Multiple Ionization <---'',/)'
      WRITE(12,'('' ---> No Multiple Ionization <---'')')

       CASE (9)
      PRINT'(/,'' ---> No m>2 Ionization <---'',/)'
      WRITE(12,'('' ---> No m>2 Ionization <---'')')

       CASE (10)
      PRINT'(/,'' ---> No Recombination/Ionization <---'',/)'
      WRITE(12,'('' ---> No Recombination/Ionization <---'')')

       CASE (11)
      PRINT'(/,'' ---> No Inner+Double+Multiple Ionization <---'',/)'
      WRITE(12,'('' ---> No Inner+Double+Multiple Ionization <---'')')

       CASE (15)
      PRINT'(/,'' ---> No (DE)EXCITATION <---'',/)'
      WRITE(12,'('' ---> No (DE)EXCITATION <---'')')

      END SELECT
      
      
      IF (iabs(NDIREC) .EQ. 1) THEN
        PRINT *, "=== DR: Burgess-Merts"
      ELSE IF (iabs(NDIREC) .EQ. 2) THEN
        PRINT *, "=== DR: Hahn"
      ELSE IF (iabs(NDIREC) .EQ. 3) THEN
        PRINT *, "=== DR: Mazzotta"
      ELSE IF (iabs(NDIREC) .EQ. 4) THEN
        PRINT *, "=== DR: Gu"
      ENDIF

      IF (NDIREC .LT. 0) PRINT *, "=== DR: goes into the g.s."
      IF (NAGGOUT .EQ. -1) PRINT *, "=== AGGREGATE excluded ==="
      IF (IFBSPR.GT.0) THEN 
        PRINT *,"=== Free-bound continuum will be generated ==="
        PRINT *,"=== ONLY MAXWELLIAN OR BEAM !!! ==="
        PRINT '(a,i2)'," === IFBSPR ===> ",IFBSPR
      ENDIF

15    FORMAT (' Temp = ',F7.1,' eV *** Ion dens = ',1P,D8.1,' cm-3',
     * ' *** Electron dens (const) = ',1PD8.1,' cm-3',/,
     * 1x,i4,' steps of ',1pd8.1,' sec from ',1PD14.7,' to',
     * 1PD14.7,' sec',/,' Input SCALE FACTOR: ',1PD6.0)
25    FORMAT (' Second T2 = ',F8.1,' eV of ',1PE10.3)
26    FORMAT('RECTANGLE Beam: ',F7.0,' eV (FW =',F7.1,' eV) of',1PE10.3)
27    FORMAT('GAUSSIAN Beam: ',F7.0,' eV (FW =',F7.1,' eV) of',1PE10.3)

40    NAGGROUT=0
      ADEN = DENI

      CALL TOTDIM(NSPMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT)
      PRINT '(''+++++  CURRENT Total Number of States ='',I6)',NDIM1

**** header for levelspd.dat and levelspp.dat ****

c      WRITE (17,177) "#      Time   "
      WRITE (18,177) "#      Time   "
177   FORMAT(A,$)

      NSTART = 50

      DO K1 = NSPMIN,NSPMAX
        DO K2 = 1,NTRMS
          IF (ITPR(K1,K2).EQ.0) CYCLE
          NSTART = NSTART + 1
          NFILEV(K1,K2) = NSTART
          
          IF (K2.GT.NNTRMS) THEN
            WRITE(FNAME,9998) K1,K2-NNTRMS,'.dat'
          ELSE
            WRITE(FNAME,9999) K1,K2,'.dat'
          ENDIF
          
          QNMBTM = QNMB0(K1,K2)
          IF (K1.EQ.NUCCH+1) QNMBTM = '_Nucleus______'

          DO KQ = 1,14
            IF (QNMBTM(KQ:KQ) .EQ. ' ') QNMBTM(KQ:KQ) = '_'
          ENDDO
c          WRITE (17,'(3x,A14,$)') QNMBTM
          WRITE (18,'(3x,A14,$)') QNMBTM

          OPEN(NSTART,FILE=FNAME)

          WRITE (NSTART,'(''#'',A14,8X,''POP'',9X,''  POP/CRE '',
     *     7X,''POP/Ion'',7X,'' POP*Ni/Dgn'',
     *     5X,''POP/Ion/Dgn'',7X,''Corona'',
     *     12X,''LTE'',12X,''CRE'',11X,''ELos         '',$)') QNMBTM
          IF (K1.EQ.NUCCH+1) WRITE(NSTART,*) ' '

        ENDDO
      ENDDO

c      WRITE (17,'(2x)')
      WRITE (18,'(2x)')

**** call the main subroutine ****
      CALL QUASI

c      IF(NAGGROUT.NE.1) GOTO 100

c      DO K1 = NSPMIN,NSPMAX
c        DO K2 = 1,NTRMS
c          IF (ITPR(K1,K2).GT.0) CLOSE(NFILEV(K1,K2),STATUS='DELETE')
c        ENDDO
c      ENDDO
c      GOTO 40

90    CONTINUE

c      CALL BINCLOSE

      CALL DO_TIME(' --- Total Run Time',1)

      CLOSE (12,STATUS='KEEP')


      STOP 'Bye...'

9999  FORMAT (I2.2,I4.4,A4)
9998  FORMAT (I2.2,'_',I4.4,A4)

      END
