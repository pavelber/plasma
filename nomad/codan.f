**********************************************************
*                        N O M A D                       /*
*               Collisional-Radiative Code               /*
* Yuri V. Ralchenko (1993-..)
* Dipti (from 2016)                                      /*
*                                                        /*
*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*


      PROGRAM NOMAD

**** calls the main subroutine QUASI

      IMPLICIT REAL*8 (A-H,O-Z)
      CHARACTER FNAME*11,FNAME1*12,QNMB*14,QNMB0*14,QNMBTM*14,ELEM*2,ANSW
      LOGICAL*4 LEXIST
      LOGICAL LASER
      REAL SECOND
      REAL*4 DEGN0,TIME,PION
      INTEGER ZI

      INCLUDE 'param.inc'

      DIMENSION NTRM(NIMIN:NIMAX),NM1(NDIM),NM2(NDIM),
     * NMT(NIMIN:NIMAX,NTRMS),NI(NIMIN:NIMAX,NTRMS),
     * NTRM0(NIMIN:NIMAX),NATRM(NIMIN:NIMAX),NATRM0(NIMIN:NIMAX),
     * NTOTRM(NIMIN:NIMAX)
      DIMENSION ENRG0(NIMIN:NIMAX,NTRMS),QNMB0(NIMIN:NIMAX,NTRMS)
     * ,DEGN0(NIMIN:NIMAX,NTRMS),LANG0(NIMIN:NIMAX,NTRMS)
     * ,KSI0(NIMIN:NIMAX,NTRMS),KSIN0(NIMIN:NIMAX,NTRMS)
     *,NI0(NIMIN:NIMAX,NTRMS),DEGMOD(NIMIN:NIMAX,NTRMS)
     * , Te_rad(5),Dil_fact(5)

      COMMON /DATA0/ ENRG0,DEGMOD,KSI0,KSIN0
     *              ,NI0,LANG0,DEGN0,QNMB0
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /DMNSN/NDIM1
      COMMON /LAGGR/ LAGGR(NIMIN:NIMAX),NCONTL
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NATRM0,NTOTRM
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
      COMMON /PLANCK/ TE_RAD,DIL_FACT,PLANCK,TEMPLN,npc
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /QONLY/ FDEVSS,SCLION 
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

c ---------------------------------------------------
      CALL READIN
c ---------------------------------------------------

c      SMX=1.D-10    !<------------- max cross section (second)
      NTRM =  NTRM0
      NATRM = NATRM0

**** ALL OUTPUT FILE NAMES ARE COMPOSED OF lower case letters ****
**** AND HAVE EXTENSION '.dat'                                ****

        OPEN (11,FILE='total.dat')
        OPEN (13,FILE='groundpp.dat')
        OPEN (14,FILE='iontotpp.dat')
        OPEN (15,FILE='param.dat')
c        OPEN (17,FILE='levelspd.dat')
c        OPEN (18,FILE='levelspp.dat')
        OPEN (23,FILE='losses.dat')

        WRITE (15,'("#",4X,"Time",13X,"TeV",6X,"Iden",9X,"Eden",9X,"Z",
     *    6X,"StDev",4X,"Skewn",6X,"Radius",6X,"RadLosses",4X,"EleLosses",5X,
     *      "RRLosses",5X,"BCen/T2",6X,"BFWidth",6X,"BT2Part")')
c        WRITE (14,'(a,100(5X,A2,A1,I2.2,6X))') "#   Time       ",
c     *    (ELEM,'_',NP1, NP1=NSPMIN,NSPMAX)
c        WRITE (23,'(a,100(2(5X,A3,I2.2,6X)))') "#   Time       ",
c     *    ('el_',NP1,'rl_',NP1, NP1=NSPMIN,NSPMAX)
c        WRITE (13,'(a,100(4X,A2,A2,A1,I2.2,5X))') "#   Time       ",
c     *    ('gs',ELEM,'_',NP1, NP1=NSPMIN,NSPMAX)

        SELECT CASE (NDDEP)

        CASE (0)
          TEV  = TEA
          ADEN = DENA
          TEV2 = TEV2A
          PT2  = DABS(PT2A)
          BC   = BCA
          BFW  = BFWA
          BP   = BPA

        CASE (1)
          TEV  = TEA
          ADEN = DENA/DENB
          TEV2 = TEV2A
          PT2  = DABS(PT2A)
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
          ELSE IF (NCROSS.EQ.3.OR.NCROSS.EQ.7) THEN
            PRINT *,'LTE'
          ENDIF
          PRINT *
        ENDIF

       IF (FDEVSS.NE.0) PRINT *,'=== SS Dev limit: ',0.1*FDEVSS
       IF (SCLION.NE.0) PRINT *,'=== IONCS scaling: ',SCLION
       IF (NDEBUG.NE.0) PRINT *,'=== Debugging with NDEBUG =',NDEBUG
       IF (NDEBUG.EQ.5) PRINT *,'=== Reducing IP lowering by a factor of 10'
       IF (NDEBUG.EQ.-8) PRINT *,'=== Adding protons (for MCF) ==='
       IF (NDEBUG.EQ.9) PRINT *,'=== Renormalizing the initial composition ==='
       IF (PT2A.LT.0.D0) PRINT *,'=== Second Maxwellian = f2*Nion ==='
       IF (NDEBUG.EQ.1) OPEN (3,FILE='debug')
       IF (NDDEP.GE.2) THEN
         PRINT '('' #############################################'')'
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

      PRINT '(A)','##############################'
      PRINT 15, TEV,ADEN,EDEN,ndt,dt,TINI,TIMEND,SCL
      PRINT '(A)','##############################'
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
      IF (PLANCK.GT.1.D-20) THEN
        PRINT '(a,f6.1,a,f7.5)',
     *   ' === Grey radiation field added with T = ',
     *    TEMPLN,' eV and field/Planck ratio = ',PLANCK
        write(*,*) '=== No. of Planck dist. points',npc,
     *        ('Te_rad:',Te_rad(i),'Dil_fact',Dil_fact(i),i=1,npc)
      ENDIF

*** Different ionization models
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
      PRINT '(/,''+++++  CURRENT Total Number of States ='',I6,/)',NDIM1

**** header for levelspd.dat and levelspp.dat ****

c      WRITE (17,177) "#      Time   "
c      WRITE (18,177) "#      Time   "
177   FORMAT(A,$)

      NSTART = 50

      DO K1 = NSPMIN,NSPMAX
        DO K2 = 1,NTRMS
          IF (ITPR(K1,K2).EQ.0) CYCLE
          NSTART = NSTART + 1
          NFILEV(K1,K2) = NSTART
          
          QNMBTM = QNMB0(K1,K2)
          IF (K1.EQ.NUCCH+1) QNMBTM = '_Nucleus______'

          DO KQ = 1,14
            IF (QNMBTM(KQ:KQ) .EQ. ' ') QNMBTM(KQ:KQ) = '_'
          ENDDO
c          WRITE (17,'(3x,A14,$)') QNMBTM
c          WRITE (18,'(3x,A14,$)') QNMBTM

          IF (K2.GT.NNTRMS) THEN
            WRITE(FNAME1,9998) K1,K2-NNTRMS,'.dat'
          	OPEN(NSTART,FILE=FNAME1)
          ELSE
            WRITE(FNAME,9999) K1,K2,'.dat'
          	OPEN(NSTART,FILE=FNAME)
          ENDIF
          

          WRITE (NSTART,'(''#'',A14,8X,''POP'',9X,''  POP/CRE '',
     *     7X,''POP/Ion'',7X,'' POP*Ni/Dgn'',
     *     5X,''POP/Ion/Dgn'',7X,''Corona'',
     *     12X,''LTE'',12X,''CRE'',11X,''ELos         '')') QNMBTM
          IF (K1.EQ.NUCCH+1) WRITE(NSTART,*) ' '

        ENDDO
      ENDDO

c      WRITE (17,'(2x)')
c      WRITE (18,'(2x)')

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

9999  FORMAT (I2.2,I5.5,A4)
9998  FORMAT (I2.2,'_',I5.5,A4)

      END

***********************************************************************

      SUBROUTINE BINCLOSE(N)
      INTEGER K,N
      LOGICAL FILEEX
      CHARACTER FILES*9
      DIMENSION FILES(3)

      FILES(1) = 'excit.bin'
      FILES(2) = 'bcfp.bin'
      FILES(3) = 'rrec.bin'
      
      DO K=1,3
        IF (N.NE.0.AND.K.NE.N) CYCLE ! skip
        INQUIRE (FILE=FILES(K),EXIST=FILEEX)
        IF (FILEEX) THEN
          OPEN (35,FILE=FILES(K))
          CLOSE(35,STATUS='DELETE')
        ENDIF
      ENDDO

      RETURN
      END SUBROUTINE BINCLOSE

***********************************************************************

      FUNCTION SVFI3B(U)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This function calculates sigma*v for ionization or
****    3-body recombination for consequent averaging over
****    electron energy distribution
**** input: U - energy
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)

      INCLUDE 'param.inc'

      INTEGER ZI
      CHARACTER QNMB*14,LO*1
      
      REAL*4 DEGN,CIBM,DEGN0,PION

      DIMENSION ENRG1(NIMIN:NIMAX,NTRMS)
      DIMENSION DEGN(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * ENRG(NIMIN:NIMAX,NTRMS)

      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /IX/ TC,TC32,IX
      COMMON /IONCOM/ CI3BI,CI3BR
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2
      COMMON /PI/ PION(NIMIN:NIMAX),QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG

      X = U/UIL + IX
c      SGM=6.51D-14/UIL/UIL/X*AA*DLOG(X)/(1.D0+BB/X/X+CC/X)
      TMP1 = DLOG(X)/X

      IF (AA.LT.0.D0) THEN
        Y = 1.D0 - 1.D0/X
        OM = -AA*DLOG(X)+BB*Y*Y+CC*Y/X+BS*Y/X/X
        SGM = 3.81D-16*OM/DEGN(ZI,IL)/UIL/X
      ELSE
        SGM = CI3BI*TMP1/(1.D0 + BB/X/X + CC/X) 
        IF (ZI .EQ. 1) GOTO 10

        SELECT CASE (IION)
        CASE (1)
         X0 = RY/UIL
         TMP2 = BS*KS*TMP1
         IF (BS .GT. 0.D0) THEN
           LO = QNMB(ZI,IL)(6:6)
         ELSE
           LO = QNMB(ZI,IL)(2:2)
         ENDIF

         SELECT CASE (LO)
           CASE ('s')
             SGM = X0**1.9529D0 * 1.7794D-16 * TMP2
           CASE ('p')
             SGM = X0**1.9090D0 * 2.1597D-16 * TMP2
           CASE ('d')
             SGM = X0**1.6681D0 * 1.2131D-16 * TMP2
         END SELECT

        CASE (2)
         SGM = 4.5D-14*BS*KS*TMP1/UIL/UIL

        END SELECT
      ENDIF

c      SGM=SGM*KS*BS
10    IF(SGM.GT.SMX) SGM = SMX
c      VEL=5.93D7*DSQRT(U)
c      EED=1.9028317D-8*VEL
c      EED=EED*DEXP(-U/TC)/TC32
c     IF(U/TC.GT.650) THEN
c       EEXE = 0.D0
c     ELSE
      EEXE = DEXP(-U/TC)
c     ENDIF
      SVFI3B = SGM*U*EEXE*COMCOE

      IF (IBP.EQ.1) THEN 
        SVFI3B = SGM*5.93D7*DSQRT(U)*BHT
      ELSEIF (IBP.EQ.2) THEN
        SVFI3B = SGM*5.93D7*DSQRT(U)*DEXP(-(U-BC)**2*COMCOG1)*COMCOG2
      ENDIF

      IF (IX.EQ.0.AND.U.LT.UIL) SVFI3B = 0.D0

      IF(SVFI3B.LT.0.D0) THEN
       IF (NDEBUG.GE.0) THEN
        PRINT  '(''SVFI3B IS NEGATIVE for '',3i6)', zi, il, iu
        PRINT '(''   X ='',6E12.4,I3)',X,BS,AA,BB,CC,SGM,IX
        CALL BINCLOSE(2)
        STOP 'ERROR in SVFI3B'
       ELSE IF (NDEBUG.EQ.-1) THEN
        PRINT  '(''SVFI3B IS NEGATIVE for '',3i6)', zi, il, iu
        PRINT '(''AA BB CC BS:'',4E14.5)',AA,BB,CC,BS
        SVFI3B = 0.D0
       ELSE
        SVFI3B = 0.D0
       ENDIF 
      ENDIF 

      IF(IX.EQ.0) RETURN
      COEF = CI3BR*X/(U + 1.D-7)
      SVFI3B = SVFI3B*COEF

      RETURN
      END

************************************************************************

      FUNCTION SVFRR(U)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This function calculates sigma*v for radiative
****    recombination for consequent averaging over
****    electron energy distribution
**** input: U - energy
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)
      INCLUDE 'param.inc'

      INTEGER ZI
      LOGICAL LRRRJ,FILEEX
      CHARACTER QNMB*14

      REAL*4 DEGN,CIBM,DEGN0,PION

      DIMENSION NTRM(NIMIN:NIMAX),NI(NIMIN:NIMAX,NTRMS),
     * NTRM0(NIMIN:NIMAX),NATRM(NIMIN:NIMAX),NATRM0(NIMIN:NIMAX)
     * ,NTOTRM(NIMIN:NIMAX)
      DIMENSION DEGN(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * ENRG(NIMIN:NIMAX,NTRMS),
     * ENRG1(NIMIN:NIMAX,NTRMS)

      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NATRM0,NTOTRM
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /RRCS/R(5),PH(6,0:5,5),NHYD,LHYD
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /LAGGR/ LAGGR(NIMIN:NIMAX),NCONTL
      COMMON /IX/TC,TC32,IX
      COMMON /PI/ PION(NIMIN:NIMAX),QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /RRNL/ RRNL(20,0:19,6),LRRRJ

            
c      ANI=NI(ZI,IL)+1-NI(ZI,1)     !<----- shifting principal quantum number
c      ANI2=ANI*ANI
c      AZI2=ZI*ZI
c      RAT=DEGN(ZI,IL)/ANI2/LAGGR(ZI)
c      SGMR=2.1D-22*RY*RY*AZI2*AZI2*RAT/U/(U+EI)/ANI2/ANI
      
c      do not worry about NXN

c       NXN = JNINT(R(1))
c       NN  = JNINT(R(3))
        NXN = R(1) + 0.1d0
        NN  = R(3) + 0.1d0

      SELECT CASE(NXN)
        CASE (-1)   ! Kramers from Sobelman Eq. (9.266)
c         SPIZ = 7.91D-18/ZI/ZI*((EI+U)/U)**3*NI(ZI,IL)
         SPIZ = 7.91D-18/ZI/ZI*(EI/(U+EI))**3*NI(ZI,IL)
c         print*,NI(ZI,IL),spiz

        CASE (1)   ! D.A.Verner et al, ApJ, 465, 487 (1996)
c         SPIZ = 1.D-18*R(3)
c         X    = (U + EI)/R(2) - R(7)
c         Y    = DSQRT(X*X + R(8)*R(8))
c         YYA  = DSQRT(Y/R(4))
c         Q    = 0.5*R(5) - 5.5 - R(9)
c         FY   = ((X - 1)*(X - 1) + R(6)*R(6))
c         FY   = FY*Y**Q/(1.D0 + YYA)**R(5)
c         SPIZ = SPIZ*FY

        CASE (2)   ! R.E.H.Clark et al, ADNDT, 1986
c         X    = (U + EI)/EI
c         CF1  = NUCCH + R(4) + R(5)/NUCCH
c         CF1  = CF1*CF1
c         CF2  = NUCCH + R(6) + R(7)/NUCCH
c         CF2  = CF2*CF2
c         SPIZ = 0.D0

c         DO K=1,NN
c           SPIZ = SPIZ + R(7+K)*X**(R(2) + K - 1)/CF1
c         ENDDO
c         DO K=NN+1,4
c           SPIZ = SPIZ + R(7+K)*X**(R(2) + K - 1)/CF2
c         ENDDO

        CASE (3)   !  [H] cross sections from D.Verner 
         X1 = (U + EI)/EI
         IF (NHYD.GE.7) THEN
           SPIZ = 7.9D-18*NHYD/X1**3/ZI/ZI
           GOTO 30
         ENDIF
         SPIZ = 0.D0
         DO LL = 0,NHYD-1
          IF (NHYD.EQ.2.AND.QNMB(ZI,IL)(6:6).EQ.'p'.AND.LL.NE.1) CYCLE
          IF (NHYD.EQ.2.AND.QNMB(ZI,IL)(6:6).EQ.'s'.AND.LL.NE.0) CYCLE
          X    = X1/PH(NHYD,LL,1)
          Q    = 3.5d0 + LL - .5D0*PH(NHYD,LL,2)
          SP   = PH(NHYD,LL,5)*(1.D0 + PH(NHYD,LL,3)/X)**PH(NHYD,LL,4)
          SP   = 8.797D-17*SP/X**Q/(1.D0 + SQRT(X))**PH(NHYD,LL,2)
          SPIZ = SPIZ + (2*LL + 1)*SP/NHYD/NHYD/NUCCH/NUCCH
         ENDDO

        CASE (4)                           ! (A+B/X+C/X/X)/X**(3.5+L)
         X = (U+EI)/EI
         SPIZ = (R(2) + R(3)/X + R(4)/X/X) * X**(-3.5-R(5)) !* BS

        CASE (5)   !  H-like nl from Rozsnyai & Jacobs, ApJ 327, 485 (1988)
         X = (U+EI)/EI
         SPIZ = COKRA * NHYD / ZI / ZI / X**3
         IF (X .LE. RRNL(NHYD,LHYD,6)) THEN
           SPIZ = SPIZ * X * RRNL(NHYD,LHYD,1) /
     *       (RRNL(NHYD,LHYD,3)+X)**RRNL(NHYD,LHYD,2)
         ELSE
           SPIZ = SPIZ * X * RRNL(NHYD,LHYD,4) /
     *       (RRNL(NHYD,LHYD,5)+X)**(LHYD+1.5D0)
         ENDIF

      END SELECT

      
30    IF (IX.EQ.-1) THEN
        SVFRR = SPIZ
        RETURN
      ENDIF

      SGMR = DEGN(ZI,IL)/DEGN(ZI+1,IU)*(U + EI)*(U + EI)/U/1.02D6*SPIZ
      IF(SGMR.GT.SMX) SGMR=SMX
      VEL = 5.93D7*DSQRT(U)

c no beam
      IF (IBP.EQ.0) THEN
        EED = 1.9028317D-8*VEL
        EED = EED*DEXP(-U/TC)/TC32
c rectangular beam
      ELSEIF (IBP.EQ.1) THEN 
        EED = BHT
c gaussian beam
      ELSEIF (IBP.EQ.2) THEN
        EED = DEXP(-(U-BC)**2*COMCOG1)*COMCOG2
      ENDIF

      SVFRR = SGMR*VEL*EED
c      if(zi.eq.63.and.il.eq.1) print*,U + EI,SGMR,SVFRR

      IF(SVFRR.LT.0.D0) THEN
       IF (NDEBUG.GE.0) THEN
        PRINT  '(''SVFRR is NEGATIVE for '',3i6,'' X='',1Pd10.3)',
     *    zi,iu,il,x
        CALL BINCLOSE(3)
        STOP 'ERROR in SVFRR'
       ELSE IF (NDEBUG.EQ.-1) THEN
        PRINT  '(''SVFRR is NEGATIVE for '',3i6,'' X='',1Pd10.3)',
     *    zi,iu,il,x
        SVFRR = 0.D0
       ELSE
        SVFRR = 0.D0
       ENDIF
      ENDIF 

      RETURN
      END
************************************************************************

      FUNCTION SVFPI(U)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
c Calcualtes sigma*v for Photoionization
c****    for consequent averaging over
c****    Planckian distribution
c**** input: U - energy
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)
      INCLUDE 'param.inc'
      EXTERNAL SVFRR

      INTEGER ZI
      LOGICAL LRRRJ,FILEEX
      CHARACTER QNMB*14

      REAL*4 DEGN,CIBM,DEGN0,PION

      DIMENSION NTRM(NIMIN:NIMAX),NI(NIMIN:NIMAX,NTRMS),
     * NTRM0(NIMIN:NIMAX),NATRM(NIMIN:NIMAX),NATRM0(NIMIN:NIMAX)
     * ,NTOTRM(NIMIN:NIMAX)
      DIMENSION DEGN(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * ENRG(NIMIN:NIMAX,NTRMS),
     * ENRG1(NIMIN:NIMAX,NTRMS)
     * ,Te_rad(5),Dil_fact(5)

      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NATRM0,NTOTRM
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /RRCS/R(5),PH(6,0:5,5),NHYD,LHYD
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /LAGGR/ LAGGR(NIMIN:NIMAX),NCONTL
      COMMON /IX/TC,TC32,IX
      COMMON /PI/ PION(NIMIN:NIMAX),QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /RRNL/ RRNL(20,0:19,6),LRRRJ
      COMMON /PLANCK/ TE_RAD,DIL_FACT,PLANCK,TEMPLN,npc

      HPLNCK = 6.626D-27
      SLIGHT = 2.99792458D10
      IX = -1

      PLDIST=0.D0
      DO i=1,npc
        PLDIST = PLDIST + Dil_fact(i)/(DEXP(U/Te_rad(i))-1.D0)
      ENDDO

      SVFPI = 8.0*PI*U**2*SVFRR(U-EI)*PLDIST/(HPLNCK/1.602D-12)**3/SLIGHT**2
      IF(SVFPI .LT.0.D0) SVFPI=0.D0

      RETURN
      END

***********************************************************************
***********************************************************************
****
**** this block is for proton-impact processes
****
****

      FUNCTION SIGEIK(ZI,IU,IL,U,H1,H2,H3,H4,H5)
      IMPLICIT REAL*8(A-H,O-Z)
      INCLUDE 'param.inc'
      INTEGER ZI
      REAL*4 H1,H2,H3,H4,H5
      
      ! scale energy to keV
      
      U1 = U*1.D-3
      
      SIGEIK = H1/U1    + H2/U1**2 +
     *         H3/U1**3 + H4/U1**4 +
     *         H5*DLOG(U1)/U1
      
      ! fits were for pi*a0^2
      
      SIGEIK = SIGEIK * 8.79735D-17

      RETURN
      END

c ....................................................................
      FUNCTION VPART(U,COEF,AMASS)
      IMPLICIT REAL*8(A-H,O-Z)
      
      VPART = DSQRT(COEF * 2.D0 * U / AMASS) * 29979245800.D0
      
      RETURN
      END


c ....................................................................
c    proton-H ionization and charge-exchange from the new book of Janev et al
c ....................................................................
      SUBROUTINE SIGHEA(SIGHHI,SIGCX,N,U)
      IMPLICIT REAL*8(A-H,O-Z)
      INCLUDE 'param.inc'
      INTEGER ZI
      DIMENSION B(3,8),A(4,6)

      DATA (B(1,J),J=1,8) /2.016D-3,3.7154D0,3.989D-2,3.1413D-1,
     *  2.1254D0,6.3990D3,6.1897D1,9.2731D3/
      DATA (B(2,J),J=1,8) /3.867D-3,1.8D0,7.1120D-3,1.2628D-3,
     *  2.0228D0,3.0389D3,9.0444D1,1.2716D3/
      DATA (B(3,J),J=1,8) /1.1167D-2,1.6314D0,7.1516D-3,4.6731D-3,
     *  1.8450D0,9.4587D2,6.9135D1,5.8954D2/

      DATA (A(1,J),J=1,6) /3.2345D0,2.3588D2,2.3713D0,3.8371D-2,
     *  3.8068D-6,1.1832D-10/
      DATA (A(2,J),J=1,6) /9.2750D-01,6.5040D3,2.0699D1,1.3405D-2,
     *  3.0842D-6,1.1832D-10/
      DATA (A(3,J),J=1,6) /3.7271D-01,2.7645D6,1.4857D3,1.5720D-3,
     *  3.0842D-6,1.1832D-10/
      DATA (A(4,J),J=1,6) /2.1336D-01,1.0000D10,1.3426D6,1.8184D-3,
     *  3.0842D-6,1.1832D-10/

      ! rescale energy to n^2*E in keV/amu
      U1 = N**2*U*1D-3
      
      SELECT CASE(N)
        CASE (4:)
          K = 3
          KX = 4
        CASE (1:3)
          K = N
          KX = N
      END SELECT
      
c      IF (N.GE.3) THEN
c        K = 3
c      ELSE
c        K = N
c      ENDIF
      
      SIGHHI = 1.D-16 * B(K,1)*N**4 *
     *  (
     *    U1**B(K,2)*DEXP(-B(K,3)*U1)/(1.D0+B(K,4)*U1**B(K,5)) +
     *    B(K,6)*DEXP(-B(K,7)/U1)*DLOG(1.D0+B(K,8)*U1)/U1
     *  )

      SIGCX = 1.D-16 * N**4 * A(KX,1) * DLOG(A(KX,2)/U1+A(KX,3)) /
     *   (
     *     1.D0 + A(KX,4)*U1 + A(KX,5)*U1**3.5D0 + A(KX,6)*U1**5.4D0
     *   )
       
      RETURN
      END

***********************************************************************
      FUNCTION SVFHX(U)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This function calculates sigma*v for excitation or
****    deexcitation by heavy particles for consequent averaging over
****    electron energy distribution
**** input: U - energy
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

***********************************************************************

      IMPLICIT REAL*8(A-H,O-Z)
      INTEGER ZI,IX,ZPROJ
      EXTERNAL HEXCS

      CHARACTER QNMB*14

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0,PION

      DIMENSION DEGN(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * ENRG(NIMIN:NIMAX,NTRMS)
      DIMENSION ENRG1(NIMIN:NIMAX,NTRMS),NI(NIMIN:NIMAX,NTRMS),
     * NTRM(NIMIN:NIMAX),NTRM0(NIMIN:NIMAX),NATRM0(NIMIN:NIMAX),
     * NATRM(NIMIN:NIMAX),NTOTRM(NIMIN:NIMAX)

      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NATRM0,NTOTRM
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
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /HEXC/ EHEAVY,COMCHX,HMASS,ZPROJ,IHEXC,LOPTU,LOPTL


      X    = U/DELE
      X1   = X + IX
      X12  = X1*X1
      X1I  = 1.D0/X1
      X12I = 1.D0/X12

      SGM = HEXCS(NI(ZI,IU),LOPTU,NI(ZI,IL),LOPTL,
     *            HMASS,X1*DELE,ZPROJ,ZI-1,-CIC,DELE)

      IF (SGM .GT. SMX) SGM = SMX
      IF (IX.EQ.0.AND.U.LT.DELE) SGM = 0.D0

c      if(zi.eq.16.and.il.eq.1.and.iu.eq.15.and.ix.eq.0) print*,x,sgm

      SVFHX = SGM * U *  DEXP(-U/TC) * COMCHX * X1/X
      IF(IX.EQ.1) SVFHX = SVFHX * DEGN(ZI,IL)/DEGN(ZI,IU)

      IF(SVFHX.LT.0.D0) THEN
       IF (NDEBUG.GE.0) THEN
        PRINT  '(''SVFHX is NEGATIVE for '',3i6,'': X1= '',1pe10.3,
     *  /,''Sigma= '',1pe11.3,'' SVFHX= '',1pe11.3,/,5(1pe11.3,1x)
     *  )',
     *  zi, il, iu, x1, sgm, svfhx
        CALL BINCLOSE(1)
        STOP 'ERROR in SVFHX'
       ELSE IF (NDEBUG.EQ.-1) THEN
        PRINT  '(''SVFHX is NEGATIVE for '',3i6,'': X1= '',1pe10.3
     *   )', zi, il, iu, x1
        SVFHX = 0.D0
       ELSE
        SVFHX = 0.D0
       ENDIF
      ENDIF 

      RETURN
      END

***********************************************************************

      FUNCTION SVFHX1(U)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Just for Sasha Marchuk

**** input: U - energy
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

***********************************************************************

      IMPLICIT REAL*8(A-H,O-Z)
      INTEGER ZI,IX,ZPROJ
      EXTERNAL HEXCS

      INCLUDE 'param.inc'

      COMMON /HEXC/ EHEAVY,COMCHX,HMASS,ZPROJ,IHEXC,LOPTU,LOPTL
      COMMON /HX1/ CIC,DELE,DEGL,DEGU,NU,NL,LU,LL
      COMMON /IX/ TC,TC32,IX
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /Z/ COKRA,RY,PI,EI,ZI

      X    = U/DELE
      X1   = X + IX
      X12  = X1*X1
      X1I  = 1.D0/X1
      X12I = 1.D0/X12

      SGM = HEXCS(N,LU,N,LL,
     *            HMASS,X1*DELE,ZPROJ,ZI-1,CIC,DELE) ! here CIC is positive because it's only used here

      IF (SGM .GT. SMX) SGM = SMX
      IF (IX.EQ.0.AND.U.LT.DELE) SGM = 0.D0

c      print*,N,LU,N,LL,
c     *            HMASS,X1*DELE,ZPROJ,ZI-1,CIC,DELE,sgm

      SVFHX1 = SGM * U *  DEXP(-U/TC) * COMCHX * X1/X
c      print*,SVFHX1
      IF(IX.EQ.1) SVFHX1 = SVFHX1 * DEGL/DEGU

      IF(SVFHX1.LT.0.D0) THEN
       IF (NDEBUG.GE.0) THEN
        PRINT  '(''SVFHX1 is NEGATIVE for '',3i6,'': X1= '',1pe10.3,
     *  /,''Sigma= '',1pe11.3,'' SVFHX1= '',1pe11.3,/,5(1pe11.3,1x)
     *  )',
     *  zi, N,LL, LU, x1, sgm, svfhx1,DELE,ix*1.0
        CALL BINCLOSE(1)
        STOP 'ERROR in SVFHX1'
       ELSE IF (NDEBUG.EQ.-1) THEN
        PRINT  '(''SVFHX1 is NEGATIVE for '',3i6,'': X1= '',1pe10.3
     *   )', zi, il, iu, x1
        SVFHX1 = 0.D0
       ELSE
        SVFHX1 = 0.D0
       ENDIF
      ENDIF 

      RETURN
      END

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
     * NATRM(NIMIN:NIMAX),NTOTRM(NIMIN:NIMAX),NATRM0(NIMIN:NIMAX)

      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NATRM0,NTOTRM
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
c      IF(IX.EQ.1) SGM = SGM * DEGN(ZI,IL)/DEGN(ZI,IU)
c      IF (ZI .Eq. 4 .AND. IL .Eq. 7 .AND. IU .EQ. 102) 
c*      PRINT '(''IL= '',i4,'' U= '',1pe10.4,'' svfx  '',1pe10.4)',IX,U,SGM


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
        SVFX = 0.D0
       ELSE
        SVFX = 0.D0
       ENDIF
      ENDIF 
      RETURN
      END

***********************************************************************

      FUNCTION GAUNT(X)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This function calculates the Gaunt factor for
****    the Van Regemorter formula
**** input: X - ratio E/deltaE
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)
      INTEGER ZI

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0

      DIMENSION DEGN(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * ENRG(NIMIN:NIMAX,NTRMS)
      DIMENSION ENRG1(NIMIN:NIMAX,NTRMS),NI(NIMIN:NIMAX,NTRMS),
     * NTRM(NIMIN:NIMAX),NTRM0(NIMIN:NIMAX),NATRM0(NIMIN:NIMAX),
     * NATRM(NIMIN:NIMAX),NTOTRM(NIMIN:NIMAX)
      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NATRM0,NTOTRM
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /CI/ DELE,CIC,IL,IU
      COMMON /EXCF/ A,B,C,D,E,F,NXN

      IF (NXN.EQ.-1) GOTO 10
      GAUNT = 0.1D0/X/X
      IF (F.GT.1D50) RETURN  !<--- F>1D50 : spin-forbidden van-Regemorter
      GAUNT = 0.2D0
      IF (CIC.GT.1D-10) RETURN
10    GAUNT = 0.276D0 * DLOG(X)
      IF (ZI.EQ.1) RETURN

      IF (NI(ZI,IL).NE.NI(ZI,IU)) THEN
        GAUNT = 0.16D0
        IF (X.GT.1.7855208D0) GAUNT = 0.276D0*DLOG(X)
        IF (ZI.EQ.NUCCH) GAUNT = 0.349D0*DLOG(X) + 0.0988D0 + 0.455D0/X
      ELSE IF (ZI.GT.2) THEN
        Q = (1.D0-1.D0/ZI)*(.7D0+1.D0/NI(ZI,IL))
        GAUNT = 0.6D0*Q + 0.276D0*DLOG(X)
      ELSE
        GAUNT = 0.31D0
        IF (X.GT.3.0746418D0) GAUNT = 0.276D0*DLOG(X)
      ENDIF

      RETURN
      END

************************************************************************

      SUBROUTINE FCT (NDIM1,T,POP,DERY,ATMP,IPAR)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This subroutine calculates r.h.s. of the basic system of
****    differential equations dN/dt=A*N
**** called from DIFGEAR
**** output: DERY
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)

      INCLUDE 'param.inc'

c      COMMON /DMNSN/NDIM1
      DIMENSION POP(NDIM1),DERY(NDIM1),ATMP(NDIM1,NDIM1),IPAR(NDIM1)
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /SCALE/ DSCL,SCL
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS)
c      COMMON /INTEGR/ AMAT(NDIM,NDIM)

      DO i=1,NDIM1
        DERY(i) = 0.D0
      END DO

      DO i = 1,NDIM1
        DO j = 1,NDIM1
          DERY(i) = DERY(i) + ATMP(i,j)*POP(j)
c          if (nm1(i).eq.2.and.nm2(i).eq.1) print*,"---",DERY(i)
        END DO
        DERY(i) = DERY(i)*DSCL
      END DO

      RETURN
      END

************************************************************************

      SUBROUTINE PEDERV (NDIM1,T,POP,ML,MU,PD,NROWPD,ATMP,IPAR)

****   calcuates Jacobian for time integration

      IMPLICIT REAL*8 (A-H,O-Z)

      INCLUDE 'param.inc'

c      COMMON /DMNSN/NDIM1
      DIMENSION POP(NDIM1),PD(NDIM1,NDIM1),ATMP(NDIM1,NDIM1),IPAR(NDIM1)
      COMMON /SCALE/ DSCL,SCL
c      COMMON /INTEGR/ AMAT(NDIM,NDIM)


      DO I = 1,NDIM1
        DO J = 1,NDIM1
          PD(I,J) = ATMP(I,J)*DSCL
        END DO
      END DO

      RETURN
      END

************************************************************************

c      SUBROUTINE FCTSRC (YY,POP,DERY)
      SUBROUTINE FCTSRC (NDIM1,T,POP,DERY,ATMP,IPAR)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This subroutine calculates r.h.s. of the basic system of
****    differential equations dN/dt=A*N
****    with source function for some level
**** called from DIFGEAR
**** output: DERY
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)

      INCLUDE 'param.inc'

c      DIMENSION POP(NDIM1),DERY(NDIM1)
      DIMENSION POP(NDIM1),DERY(NDIM1),ATMP(NDIM1,NDIM1),IPAR(NDIM1)
      COMMON /DMTRM/NM1,NM2,NMT
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS)
      COMMON /SCALE/ DSCL,SCL /SOURCE/ SRCAMP,TIMEND,ISOURC,ISRCLV
      COMMON /INTEGR/ AMAT(NDIM,NDIM)

      DO i=1,NDIM1
        DERY(i)=0.D0
      END DO

      IF (ISOURC.EQ.1) THEN                   ! Linear amount
        DERY(NMT(ISRCLV,1)) = SRCAMP
c        print*,"===",DERY(NMT(ISRCLV,1))
      ELSE IF (ISOURC.EQ.2) THEN              ! Parabolic amount
        DERY(NMT(ISRCLV,1)) = SRCAMP*YY*DSCL
      ELSE IF (ISOURC.EQ.3) THEN              ! Cubic amount
        DERY(NMT(ISRCLV,1)) = 4.D0*SRCAMP*YY/TIMEND*DSCL*
     *    (1.D0-YY*DSCL/TIMEND)
        IF (DERY(NMT(ISRCLV,1)).LT.0.D0) DERY(NMT(ISRCLV,1)) = 0.D0
      ELSE IF (ISOURC.EQ.4) THEN              ! Cubic amount
        DERY(NMT(ISRCLV,1)) = SRCAMP*YY*DSCL*YY*DSCL
      ENDIF

      DO i = 1,NDIM1
        DO j = 1,NDIM1
          DERY(i) = DERY(i) + ATMP(i,j)*POP(j)
          if (nm1(i).eq.ISRCLV.and.nm2(i).eq.1) print*,DERY(i)
        END DO
        DERY(i) = DERY(i)*DSCL
      END DO

      RETURN
      END


***********************************************************************

      SUBROUTINE AGGR(NMIN0,NMAX,LAG,LAI,EI,EI1,ZI,POP,NGNG,DEIT,DEB,
     *          NSPCMIN)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here calculated are the energies of the aggregates, oscillator 
****    strengths and all related to aggregates
**** output parameters: EI1,NGNG,DEIT,LAG,NMAX
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER ZI!,ZII  ! ZII is needed not to spoil ZI
      CHARACTER QNMB*14,QNMB0*14

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0,PION,EI,IZZ

      DIMENSION CIBM(NIMIN:NIMAX,NTRMS),NI(NIMIN:NIMAX,NTRMS),
     * NTRM(NIMIN:NIMAX)
     * ,ENRG(NIMIN:NIMAX,NTRMS),DEGN(NIMIN:NIMAX,NTRMS),
     * ENRG1(NIMIN:NIMAX,NTRMS)
     * ,POP(NDIM),NATRM(NIMIN:NIMAX),NTOTRM(NIMIN:NIMAX),
     * NTRM0(NIMIN:NIMAX),NATRM0(NIMIN:NIMAX)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS)
      DIMENSION ENRG0(NIMIN:NIMAX,NTRMS),QNMB0(NIMIN:NIMAX,NTRMS),
     * DEGN0(NIMIN:NIMAX,NTRMS)
     * ,KSI0(NIMIN:NIMAX,NTRMS),
     * KSIN0(NIMIN:NIMAX,NTRMS),DEGMOD(NIMIN:NIMAX,NTRMS)
     * ,NI0(NIMIN:NIMAX,NTRMS),LANG0(NIMIN:NIMAX,NTRMS)
      COMMON /DATA0/ ENRG0,DEGMOD,KSI0,KSIN0
     *              ,NI0,LANG0,DEGN0,QNMB0
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /NAG/NAGGROUT,NAGNAG(NIMIN:NIMAX)
      COMMON /NINP/ TINI,DT,NAGGOUT,Ndt,NCROSS,NDDEP,NDIREC,NMNPP,NOPAC
     * ,NSPECT,NSPZ,NEED
      COMMON /DMTRM/NM1,NM2,NMT   /DMNSN/NDIM1
      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NATRM0,NTOTRM
      COMMON /PI/ PION(NIMIN:NIMAX),QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /LAGGR/ LAGGR(NIMIN:NIMAX),NCONTL     
     *   /CIAG/ CIAG(NIMIN:NIMAX,NTRMS)
      COMMON /ZMEAN/ZMEAN,Z2MEAN,Z2ION,ELOSST,RLOSST,RRLOST
      COMMON /EFFTMP/EFFTMP,EFFRAD,GAMINS,NOSPCT,IPROWD,NEXCL,ILNSPL

      BOHR = 0.529177D-08
      RY = 13.6057D0
      LAG0 = LAG
      LAI0 = LAI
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
	  
        CASE (4)            !EK model
          REK = 0.620D0/(EDEN+ADEN)**0.333
          DEIT = 2.D0*RY*ZI*BOHR/REK

        CASE(9)
          DEIT = 0.D0

        CASE DEFAULT 
          STOP 'ERROR: WRONG VALUE OF NCONTL'

      END SELECT

      IF (NDEBUG.EQ.5) DEIT = DEIT/10.D0


      EI1 = EI - DEIT         ! New ionization potential
c     IF (EI1.LT.EI*.1D0) EI1=EI*.01D0  ! New IP can't be negative...
      IF (EI1.LT.0.D0) THEN
         NGNG = 0
         NTRM(ZI) = 0
         NATRM(ZI) = 0
         NTOTRM(ZI) = 0
      GO TO 16
      ENDIF

      IF (ZI.EQ.NSPMIN) THEN 
        WRITE (12,100) EDEN,CHDEN,DEB
        WRITE (12,*) ' Z   NTRM  NATRM  NTOTRM      IP       DEIT     RS'
      ENDIF

100   FORMAT(/,'EDen =',1PE10.3,2x,'ChDen =',1PE10.3,2x,'R(Debye) =',
     * 1PE10.3)

c      IF (EI1.LT.0.D0) THEN 
c        IF (DABS(POP(NMT(ZI,1))).LT.1.D-15) THEN
c          EI1 = 1.D0
c          PRINT '(a,i3,a)','   @*@*@*@ IP Lowering > IP for Z =',ZI,
c     *     ' but ground state''s POP < 1D-15'
c        ELSE
c          PRINT '(a,i3,a)','   @*@*@*@ IP Lowering > IP for Z =',ZI
c          STOP 'ERROR: Do you REALLY have such a huge density?..'
c        ENDIF
c      ENDIF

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
         NIcut = MAXVAL(NI0(ZI,1:LAG))
	     LIcut = 0
	     itemp = 0
	     DO J2 = 1, LAG
	       IF (NI0(ZI,J2) == NIcut) itemp = LANG0(ZI,J2)
	       IF (LIcut < itemp) LIcut = itemp
	     END DO  

         IF (LAG0-J1) 20,16,21

20       DO J2 = NATRM0(ZI),1, -1
            LAI = J2     !This level becomes last A.I. state
            IF (NI0(ZI,J2+NNTRMS) .GT. NIcut .OR. (NI0(ZI,J2+NNTRMS) .EQ. NICut
     *        .AND. LANG0(ZI,J2+NNTRMS) .GT. LICut)) CYCLE
            IF (NI0(ZI,J2+NNTRMS) .LT. NICut .OR. (NI0(ZI,J2+NNTRMS) .EQ. NICut
     *        .AND. LANG0(ZI,J2+NNTRMS) .LE. LICut)) EXIT 
	     ENDDO 

c            IF (NI0(ZI,NNTRMS+LAI+1) .LE. NIcut) LAI=LAI+1

         CALL TOTDIM(NSPCMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT)
         DO J2 = NDIM1,NMT(ZI,LAI+J1)+1,-1    ! New levels appear and all levels
           PP = POP(J2-J1+LAG0-LAI+LAI0)           ! from the NEW list get old
           POP(J2) = PP                   ! populations
         ENDDO
         IF (LAI0 > 0) THEN 
         DO J2 = NMT(ZI,LAI0+J1),NMT(ZI,J1)+1,-1    ! New levels appear and all levels
           PP = POP(J2-J1+LAG0)            ! from the NEW list get old
           POP(J2) = PP                   ! populations
         ENDDO
         ENDIF
        DO J2 = LAG0+1,J1
           PRINT '(a,i2,"/",i3.3,3x,a)','       >>> Level APPEARED: ',
     *      ZI,J2,QNMB0(ZI,J2)
           POP(NMT(ZI,J2)) = 0.D0
         ENDDO
	 
         DO J2 = J1+LAI0+1,J1+LAI
           PRINT '(a,i2,"/",i3.3,3x,a)','       >>> Level APPEARED: ',
     *      ZI,J2,QNMB0(ZI,NNTRMS+J2-J1)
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
c        CALL TOTDIM(NSPCMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT) !???
         DO J2 = J1+1,LAG0
           PRINT '(a,i2,"/",i6.6,3x,a," * POP = ",1PE14.7)',
     *      '       <<< Level DISAPPEARED: ',ZI,J2,QNMB0(ZI,J2),
     *      POP(NMT(ZI,J2))
           PC = PC+POP(NMT(ZI,J2))            ! collects lost populations
         ENDDO
	 
          DO J2 = LAI0,0,-1
            LAI = J2   ! This level becomes last A.I. state
            IF (NI0(ZI,J2+NNTRMS) .GT. NIcut .OR. (NI0(ZI,J2+NNTRMS) .EQ. NICut
     *        .AND. LANG0(ZI,J2+NNTRMS) .GT. LICut)) CYCLE
            IF (NI0(ZI,J2+NNTRMS) .LT. NICut .OR. (NI0(ZI,J2+NNTRMS) .EQ. NICut
     *        .AND. LANG0(ZI,J2+NNTRMS) .LE. LICut)) EXIT 
	  ENDDO
 
         DO J2 = LAG0+LAI+1,LAG0+LAI0
           PRINT '(a,i2,"/",i6.6,3x,a," * POP = ",1PE14.7)',
     *      '       <<< Level DISAPPEARED: ',ZI,J2,QNMB0(ZI,NNTRMS+J2-LAG0),
     *      POP(NMT(ZI,J2))
           PC = PC+POP(NMT(ZI,J2))            ! collects lost populations
         ENDDO	
	          
         CALL TOTDIM(NSPCMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT)
         DO J2=NMT(ZI,J1)+1,NMT(ZI,LAI+J1)       ! all levels from the NEW list 
           PP = POP(J2+LAG0-J1)         ! get old populations
           POP(J2) = PP
         ENDDO           

         DO J2=NMT(ZI,J1+LAI)+1,NDIM1       ! all levels from the NEW list 
           PP = POP(J2+LAG0-J1+LAI0-LAI)         ! get old populations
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

      CALL TOTDIM(NSPCMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT) 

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
101   FORMAT (i3,i7,i7,i8,F10.3,F10.3,1PE10.3,0P,F10.3)
      RETURN
      END

************************************************************************

      SUBROUTINE READIN

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here input information is read from files:
****    IN*.INP, BCFP.INP, EXCIT.INP, PARAM.INP, RREC.INP, ...
**** output: various arrays (with 0 at the end)
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

       IMPLICIT REAL*8 (A-H,O-Z)
       CHARACTER ELEM*2,LOUT*1,QNMB*14,QNMB0*14,CC6*2,QN*6,LTEMP*1
       INTEGER ZI,ZPROJ
       LOGICAL LASER,FILEEX,LRRRJ
       EXTERNAL LANG
       REAL*4 BS1,BS2,BS3,BS4,XOSC,XX(16)

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0,PION

       DIMENSION NZ(NIMIN:NIMAX),NTRM(NIMIN:NIMAX),PION(NIMIN:NIMAX),
     * DEGN0(NIMIN:NIMAX,NTRMS)
     *  ,NI(NIMIN:NIMAX,NTRMS),ENRG(NIMIN:NIMAX,NTRMS),
     * NATRM(NIMIN:NIMAX),
     * DEGN(NIMIN:NIMAX,NTRMS)
     *  ,QNMB(NIMIN:NIMAX,NTRMS),NTRM0(NIMIN:NIMAX),NTOTRM(NIMIN:NIMAX),
     * NI0(NIMIN:NIMAX,NTRMS),NATRM0(NIMIN:NIMAX)
     *  ,ENRG0(NIMIN:NIMAX,NTRMS),QNMB0(NIMIN:NIMAX,NTRMS)
     *  ,ENRG1(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * NHIGHN(NIMIN:NIMAX),LANG0(NIMIN:NIMAX,NTRMS),
     * DEGMOD(NIMIN:NIMAX,NTRMS)
       DIMENSION NMIN(NIMIN:NIMAX)
       DIMENSION A1(NIMIN:NIMAX),B1(NIMIN:NIMAX),C1(NIMIN:NIMAX),
     * KSI(NIMIN:NIMAX,NTRMS),
     *  KSIN(NIMIN:NIMAX,NTRMS)
     * ,KSI0(NIMIN:NIMAX,NTRMS),KSIN0(NIMIN:NIMAX,NTRMS),
     *  Te_rad(5),Dil_fact(5)
       
       COMMON /COMP/ COMP(NIMIN:NIMAX,NTRMS)
       COMMON /RREC/ 
     * EXTRA(NIMIN:NIMAX,NTRMS),EXTRA0(NIMIN:NIMAX,NTRMS)
       COMMON /NZ/ NUCCH,NZ,NMIN
       COMMON /NAG/ NAGGROUT,NAGNAG(NIMIN:NIMAX)
       COMMON /IONIZ/ A1,B1,C1,KSI,KSIN
       COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /DATA0/ ENRG0,DEGMOD,KSI0,KSIN0
     *              ,NI0,LANG0,DEGN0,QNMB0
       COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
       COMMON /TDPAR/ TEA,TEB,TEC,DENA,DENB,DENC,DEND,EDENA,EDENB,EDENC
     * ,EDEND,BCA,BCB,BCC,BPA,BPB,BPC,BFWA,BFWB,BFWC
     * ,TEV2A,TEV2B,TEV2C,PT2A,PT2B,PT2C
       COMMON /BEAM/ BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
       COMMON /DMNSN/ NDIM1
       COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NATRM0,NTOTRM
       COMMON /PI/ PION,QNMB
       COMMON /Z/COKRA,RY,PI,EI,ZI
       COMMON /NINP/TINI,DT,NAGGOUT,NDT,NCROSS,NDDEP,NDIREC,NMNPP,NOPAC
     *  ,NSPECT,NSPZ,NEED
       COMMON /SCALE/ DSCL,SCL /SOURCE/ SRCAMP,TIMEND,ISOURC,ISRCLV
       COMMON /LAGGR/ LAGGR(NIMIN:NIMAX),NCONTL
       COMMON /EXTDEP/ TIMEDP(NPI),TEMPDP(NPI),DENIDP(NPI),DENEDP(NPI)
     *  ,PCBEAM(NPI),CNBEAM(NPI),FWBEAM(NPI),RADIDP(NPI),XTR(NPI)
       COMMON /TOLER/ TOLII,TOLSI,TOLSM
       COMMON /NNION/NNION(NIMIN:NIMAX,NATRMS)
       COMMON /R/ ENRG1,ENRG,DEGN,CIBM
       COMMON /EFFTMP/EFFTMP,EFFRAD,GAMINS,NOSPCT,IPROWD,NEXCL,ILNSPL
       COMMON /ELEM/ ELEM
       COMMON /MAZZ/ DMAZZ(2:NIMAX,8),GUFAC(NIMIN:NIMAX,0:1,16)
       COMMON /EXTINP/ EXTINP(NEXTIN,5), ALASER(NEXTIN,0:8), NEXTRN, 
     *    NLASTR, LASER
       COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
       COMMON /READQU/ IADENZ
       COMMON /FBSPCT/ FBEUPP,FBELOW,IFBSPR,IFBPNT,IEFFI
       COMMON /PLANCK/ TE_RAD,DIL_FACT,PLANCK,TEMPLN,npc
       COMMON /RRNL/ RRNL(20,0:19,6),LRRRJ
       COMMON /HEXC/ EHEAVY,COMCHX,HMASS,ZPROJ,IHEXC,LOPTU,LOPTL
       COMMON /QONLY/ FDEVSS,SCLION 

      RY=13.6057D0
      QNMB0 = ' '
      QNMB  = ' '
      NNION = 0

**** READING INPUT FILE 'IN1.INP'
      OPEN (20,FILE='IN1.INP',ERR=400)
      
**** reading the first (technical) line
      READ (20,100) ELEM,NUCCH,NSPMIN,NSPMAX,NEXCL,NDDEP,NCONTL,
     *  NDIREC,NDEBUG,NAGGOUT,NCROSS,NAIOUT,SCL,IPR,IKU,IION,ICOMP,IREC,
     *  NMNPP,NOPAC,RADIUS,NSPECT,ISOURC,ISRCLV,SRCAMP,EFFTMP,EFFRAD,
     *  IPROWD,IADENZ,IFBSPR,NEED,ILNSPL,GAMINS,PLANCK,TEMPLN,CXF,
     *  IHEXC,HMASS,ZPROJ,EHEAVY,FDEVSS,SCLION
100   FORMAT (A2,3I3,3I1,
     *  5I2,1PD6.0,2I2,2I1,I2,
     *  I3,I2,1PD8.1,3I2,1PD8.1,0P,f4.1,1x,f7.1,
     *  i3,i1,i2,i1,i1,1x,1PD8.1,1PD8.1,0P,F6.1,1PD8.1,
     *  I2,1PD8.1,I2,1PD8.1,1X,0P,F3.1,1X,F3.1)
     
     
c  defaults
      IF (SCLION.EQ.1.D0) SCLION = 0.D0
c         stop

**** writing the first (technical) line into inform.dat
      WRITE (12,101) ELEM,NUCCH,NSPMIN,NSPMAX,NEXCL,NDDEP,NCONTL,
     *  NDIREC,NDEBUG,NAGGOUT,NCROSS,NAIOUT,SCL,IPR,IKU,IION,ICOMP,IREC,
     *  NMNPP,NOPAC,RADIUS,NSPECT,ISOURC,ISRCLV,SRCAMP,EFFTMP,EFFRAD,
     *  IPROWD,IADENZ,IFBSPR,NEED,ILNSPL,GAMINS,PLANCK,TEMPLN,CXF,
     *  IHEXC,HMASS,ZPROJ,EHEAVY,FDEVSS,SCLION
101   FORMAT ('ELEM=',A2,'| NUCCH=',I3,'| NSPMIN=',I3,'| NSPMAX=',I3,/,
     *  ' NEXCL,NDDEP,NCONTL:',3(I1,1x),/,
     *  ' NDIREC,NDEBUG,NAGGOUT,NCROSS,NAIOUT:',5(I2,1x),/,
     *  ' SCL,IPR,IKU,IION,ICOMP,IREC:',1PD6.0,1x,2(I2,1x),2(I1,1x),1x,I2,/,
     *  ' NMNPP,NOPAC,RADIUS,NSPECT,ISOURC,ISRCLV:',I3,I2,1PD8.1,3I2,/,
     *  ' SRCAMP,EFFTMP,EFFRAD:',1PD8.1,1x,0P,f4.1,1x,f7.1,/,
     *  ' IPROWD,IADENZ,IFBSPR,NEED,ILNSPL:',i3,1x,i1,1x,i2,1x,i1,1x,i1,1x,/,
     *  ' GAMINS,PLANCK,TEMPLN,CXF:',1PD8.1,1x,1PD8.1,1x,0P,1x,F6.1,1x,1PD8.1,/,
     *  ' IHEXC,HMASS,ZPROJ,EHEAVY,FDEVSS,SCLION:',I2,1PE8.1,I2,1PE8.1,1X,0P,F4.1,1X,F4.1)

**** checking the compiled version
      IF (NSPMIN.LT.NIMIN.OR.NSPMAX.GT.NIMAX) THEN
       PRINT *,'NSPMIN vs NIMIN:',NSPMIN,NIMIN
       PRINT *,'NSPMAX vs NIMAX:',NSPMAX,NIMAX
       PRINT *,
     * '*** Ion limits do not correspond to the compiled code. ',
     * 'Please recompile.'
       STOP
      END IF

      READ (20,103) TOLII,TOLSI,TOLSM
      READ (20,104) TEA,TEB,TEC,TEV2A,TEV2B,TEV2C,PT2A,PT2B,PT2C
     *             ,BCA,BCB,BCC,BFWA,BFWB,BFWC,BPA,BPB,BPC
      BACKSPACE 20
      READ (20,105) DENA,DENB,DENC,DEND,EDENA,EDENB,EDENC,EDEND,DT,NDT
      WRITE (12,103) TOLII,TOLSI,TOLSM
      WRITE (12,104) TEA,TEB,TEC,TEV2A,TEV2B,TEV2C,PT2A,PT2B,PT2C
     *             ,BCA,BCB,BCC,BFWA,BFWB,BFWC,BPA,BPB,BPC
      WRITE (12,105) DENA,DENB,DENC,DEND,EDENA,EDENB,EDENC,EDEND,DT,NDT

      IF (NDT.EQ.0.OR.DT.EQ.0.D0) STOP 'Zero time steps'


**** beam half width should be smaller than beam energy ****
      IF (BFWA.GT.2.D0*BCA) THEN
        PRINT *,"=== BFWA: ",BFWA,"  BCA: ",BCA
        STOP 'ERROR: --> BFWA/2 > BCA <--'
      ENDIF
      
      NSPZ = 0
      IF (NSPECT.LT.0) THEN
        NSPECT = -NSPECT
        NSPZ = 1
      ENDIF
      IF (NSPECT.EQ.9) NSPECT = 99
      IF (NSPECT.EQ.98) NSPZ = 1

      IF (EFFTMP.LT.1.D-10) EFFTMP = 1.D0
c     IF (IPROWD.EQ.0) IPROWD = 20

**** fictious radius for spectrum synthesis
      IF (NOPAC.EQ.0) RADIUS=5.D-11

      DENI=DENA
      IF (NDDEP.EQ.1) DENI=DENA/DENB

      DSCL = 1.D0/SCL
      TEV232=TEV2**1.5D0
          
      PRINT '(/,''  Element: '',A2,/,''  Ions included (Zspec): MIN = ''
     * ,I2,''  *  MAX = '',I2,/)',ELEM,NSPMIN,NSPMAX

c102   FORMAT (I3,3I4,F9.3,1X,I4,1X,3F9.4)
103   FORMAT (20X,1PD7.0,11X,1PD7.0,10X,1PD7.0)
104   FORMAT (6(36X,1PD12.5,5X,1PD12.5,5X,1PD12.5,/))
105   FORMAT (2(36X,1PD12.5,5X,1PD12.5,5X,1PD12.5,/,36X,1PD12.5,/),
     * 5X,1PD8.1,17X,I5)


      NELMAX = MIN(NSPMAX,NUCCH)
      NATRM0 = 0
      NTRM0 = 0

      PRINT '(A)', '+++++++++++++++++++++++++++++'
      DO k = NSPMIN,NSPMAX
      
        READ (20,*,ERR=410) NZ(k),NTRM0(k),NATRM0(k),NHIGHN(k),PION(k)
     *    ,LAGGR(k),A1(k),B1(k),C1(k)
        PRINT '(A,I2,A,I5,A,I5)','Z=',NZ(K),' NTRM0=',NTRM0(k),' NATRM0=',NATRM0(k)
        IF (NATRM0(k).GT.NATRMS) THEN
          PRINT '(I5,A,I5,A,I2)',NATRM0(k),' > ',NATRMS,' for Z=',k
          STOP 'ERROR in READIN: Number of auto states is too large. 
     *     Recompile...'
        ENDIF
        IF (NTRM0(k).GT.NNTRMS) THEN
          PRINT '(I5,A,I5,A,I2)',NTRM0(k),' > ',NNTRMS,' for Z=',k
          STOP 'ERROR in READIN: Number of states is too large. 
     *    Recompile...'
        ENDIF
      ENDDO
      PRINT '(A)', '+++++++++++++++++++++++++++++'
      PRINT *

      IF (CXF.GT.0.D0) PRINT '(a,1PD8.1,/)',"  >>>> CX factor: ",CXF
      IF (CXF.LT.0.D0) PRINT '(a,1PD8.1,a/)',"  >>>> CX factor: ",CXF,
     *     '  |  CTMC values for CX cross sections'

**********************************************
****  READING DATA FOR A SPECIFIC STATE   ****
****  NI - PRINCIPAL QUANTUM NUMBER       ****
**********************************************

      DO J=NSPMIN,NSPMAX
        READ (20,'(I2)') NZC
        IF(NUCCH-NZC) 681,683,683
681     READ (20,'(A14,23X,I1,D9.2)') QNMB(NZC,1),ITPR(NZC,1),
     *   COMP(NZC,1)
        ENRG(J,1)=0.
        DEGN(J,1)=1.
        CYCLE
683     DO 76 J1=1,NTRM0(NZC)
          READ (20,200,err=274) CC6,KSIN0(NZC,J1),NI0(NZC,J1),LOUT,
     *    KSI0(NZC,J1),QN,IDEGN,ENRG0(NZC,J1),ITPR(NZC,J1),
     *    COMP(NZC,J1),EXTRA0(NZC,J1)

**** informing on extra processes added ****
          IF (CXF.GE.0.D0) THEN 
            EXTRA0(NZC,J1) = EXTRA0(NZC,J1)*CXF
          ELSE IF (CXF.LT.0.D0) THEN 
            IF (J1.EQ.1) EXTRA0(NZC,J1) = DABS(CXF)*1.D-15*NZC      ! CTMC z*1e-15 cross section
          ENDIF

          IF (DABS(EXTRA0(NZC,J1)).GT.1D-50) 
     *      PRINT '(a,i2,a,i5,a,1P,E10.3)',
     *      '    ===>>> Attention: EXTRA processes added for z = ',
     *      NZC,'   No =',J1,'   Rate =',EXTRA0(NZC,J1)

 
          IF (KSI0(NZC,J1).EQ.0) KSI0(NZC,J1)=1

          IF (IDEGN.LT.0) THEN
c     *      STOP 'ERROR: Please check the statistical weights...'

c --- hyperfine for J=3 of Ni-like!!!! ------------------------

            DEGN0(NZC,J1) = -IDEGN
            DEGN0(NZC,J1) = DEGN0(NZC,J1)/3.D0
          ELSE
            DEGN0(NZC,J1)=IDEGN
          ENDIF

          WRITE (QNMB0(NZC,J1),201) CC6,KSIN0(NZC,J1),NI0(NZC,J1),LOUT,
     *      KSI0(NZC,J1),QN
          LANG0(NZC,J1) = LANG(LOUT)

****   checking the order of energies ****
          IF (J1.EQ.1) GOTO 76
          IF (ENRG0(J,J1).LE.ENRG0(J,J1-1)) THEN
            WRITE (*,'('' For Zsp='',I2,'' and state number='',
     *        I5,'' energy '',F20.5,'' NOT GREATER than previous '',F20.5)')
     *        J,J1,ENRG0(J,J1),ENRG0(J,J1-1)
            STOP 
     *      'ERROR in READIN: Please, change the order of energies...'
          ENDIF

          IF (ENRG0(NZC,J1).GE.PION(NZC)) THEN
            PRINT *,'zi =',NZC,'  il =',J1,' en=',ENRG0(NZC,J1)
            STOP 
     *       'ERROR in READIN: TERM/LEVEL ENERGY > IONIZATION POTENTIAL'
          ENDIF
76      CONTINUE

****  reading data for autoionizing states            ****
       IF(NATRM0(NZC).EQ.0) CYCLE
       READ (20,*)
       DO 176 J2=NNTRMS+1,NNTRMS+NATRM0(NZC)
         IF (NAIOUT.EQ.1) THEN 
           READ (20,*)
           CYCLE
         ENDIF
         READ (20,200,err=276) CC6,KSIN0(NZC,J2),NI0(NZC,J2),LOUT,
     *     KSI0(NZC,J2),QN,IDEGN,ENRG0(NZC,J2),ITPR(NZC,J2),
     *     COMP(NZC,J2),EXTRA0(NZC,J2)

        IF(ENRG0(NZC,J2).LT.PION(NZC)) THEN
          PRINT*," +++ Energy for AI state ",NZC,J2," smaller than ionization potential"
          PRINT*,ENRG0(NZC,J2),' ',PION(NZC)
          STOP
        ENDIF

        IF (CXF.GE.0.D0) EXTRA0(NZC,J2) = EXTRA0(NZC,J2)*CXF
         IF (DABS(EXTRA0(NZC,J2)).GT.1D-50) 
     *      PRINT '(a,i2,a,i5,a,1P,E10.3/)',
     *      '=== Attention: EXTRA processes added for z =',
     *      NZC,' No =',J2,' Rate =',EXTRA0(NZC,J2)

         IF (KSI0(NZC,J2).EQ.0) KSI0(NZC,J2) = 1
         DEGN0(NZC,J2) = IDEGN
         NNION(NZC,J2-NNTRMS) = 1
         WRITE (QNMB0(NZC,J2),201) CC6,KSIN0(NZC,J2),NI0(NZC,J2),LOUT,
     *     KSI0(NZC,J2),QN
          LANG0(NZC,J2) = LANG(LOUT)

****   checking the order of energies ****
         IF (J2.EQ.NNTRMS+1) GOTO 176
         IF (ENRG0(J,J2).LT.ENRG0(J,J2-1)) THEN
           WRITE (*,'('' For Zsp='',I2,'' and AUTO term/level number='',
     *       I5,'' energy '',F15.5,'' NOT GREATER than previous'')')
     *       J,J2,ENRG0(J,J2)
           STOP 
     *     'ERROR in READIN: Please, change the order of energies...'
         ELSE IF (ENRG0(J,J2).EQ.ENRG0(J,J2-1)) THEN
           ENRG0(J,J2) = ENRG0(J,J2) +0.00001D0 
         ENDIF
176    CONTINUE
       IF (NAIOUT.EQ.1) NATRM0(NZC) = 0
      END DO

920     CONTINUE

      DO J0 = NSPMIN,NSPMAX
        NMIN(J0)=1
        DO J01=1,NTRM0(J0)
          IF (NI0(J0,J01).GE.NMIN(J0)) NMIN(J0)=NI0(J0,J01)+1
        ENDDO
      ENDDO

      CLOSE(20)          !<--- Closing current input file

200   FORMAT(1X,A2,2I2,A1,I2,A6,1X,I6,F13.5,1X,I1,2D9.2)
c200   FORMAT(1X,A2,2I2,A1,I2,1X,A5,1X,I5,F14.5,1X,I1,2D9.2)
201   FORMAT(A2,I1,I2,A1,I1,1X,A6)
c201   FORMAT(A2,I1,1X,I1,A1,I1,1X,A5)
202   FORMAT(I2,A1,1X,I2,A1,F3.1)

****************************************************************
**** reading coll/osc strengths from 'EXCIT.INP' ****

      INQUIRE(FILE='excit.bin',EXIST=FILEEX)
      IF (.NOT.FILEEX) THEN
        OPEN (36,FILE='excit.bin',FORM='UNFORMATTED')
        OPEN (35,FILE='EXCIT.INP',ERR=500)
        
        DO
c          READ (35,*)
c          READ (35,*)
1235      READ (35,*,END=1234,ERR=1029) 
     *      NRZ,NRL,NRU,XX(7),(XX(J),J=1,6),XOSC

          IF (NRZ.GT.NSPMAX.OR.NRZ.LT.NSPMIN) CYCLE
          IF (NRL.GT.NTRM0(NRZ).OR.NRU.GT.NTRM0(NRZ).
     *      OR.NRL.LT.(-NATRM0(NRZ)).OR.NRU.LT.(-NATRM0(NRZ))) CYCLE

          WRITE (36,ERR=511) NRZ,NRL,NRU,(XX(J),J=1,7),XOSC

        ENDDO
      ENDIF

 1234 CONTINUE
      CLOSE(35)
      CLOSE(36)

 1324 CONTINUE

****************************************************************
**** reading photoionization cross sections from 'RREC.INP' ****

      INQUIRE(FILE='rrec.bin',EXIST=FILEEX)
      IF(.NOT.FILEEX) THEN
        OPEN (38,FILE='rrec.bin',FORM='UNFORMATTED')
        OPEN (35,FILE='RREC.INP',ERR=800)
        DO
          READ (35,*,END=1334,ERR=800) NRZ,NRL,NRU,(XX(J),J=1,5)
          IF (NRZ.GE.NSPMAX.OR.NRZ.LT.NSPMIN) CYCLE
c          IF (NRL.GT.NTRM0(NRZ)) NRL = NTRM0(NRZ) - NRL
c          IF (NRU.GT.NTRM0(NRZ+1)) NRU = NTRM0(NRZ+1) - NRU

          WRITE(38,ERR=811) NRZ,NRL,NRU,(XX(J),J=1,5)
        ENDDO
1334  CLOSE(35)
      CLOSE(38)

      ENDIF

*******************************************************************
**** reading nl-photoionization cross sections from 'RRRJ.INP' ****
**** H-like ion only; Rozsnyai and Jacobs, Ap.J. 327, 485 (1988)***

      IF (NSPMAX.EQ.NUCCH+1) THEN

        INQUIRE (FILE='RRRJ.INP',EXIST=FILEEX)
        LRRRJ = .FALSE.

        IF (FILEEX) THEN
          LRRRJ = .TRUE.
          WRITE (*,*) '=== Making use of nl-photo cross sections ==='
          OPEN (35,FILE='RRRJ.INP',ERR=820)
1336      READ (35,*,END=1337,ERR=1337) NN,NL,(RRNL(NN,NL,J),J=1,6)

          GOTO 1336
1337      CLOSE(35)
        ENDIF

        FILEEX = .FALSE.

      ENDIF


*******************************************************************
**** reading proton-impact excitation CSs from EXCIH.INP       ****
**** Calculated by O. Marchuk, eikonal approximation, Aug 2009 ****

      INQUIRE (FILE='EXCIH.INP',EXIST=FILEEX)

      IF (FILEEX) THEN
        OPEN (39,FILE='excih.bin',FORM='UNFORMATTED',ERR=822)
        WRITE (*,*) 
     *       '=== Making use of eikonal proton cross sections ==='
        OPEN (35,FILE='EXCIH.INP',ERR=821)
1346    READ (35,*,END=1347,ERR=1347) NNZ,NLOW,NUPP,
c     *            (EXCIH(NNZ,NUPP,NLOW,J),J=1,5)
     *            (XX(J),J=1,5)
        WRITE(39,ERR=823) NNZ,NLOW,NUPP,(XX(J),J=1,5)
        GOTO 1346
1347    CLOSE(35)
        CLOSE(39)
      ENDIF

****************************************************************
**** reading dielectronic rates from 'MAZZ.INP' ****

      IF (IABS(NDIREC).EQ.3) THEN

        PRINT *,'=== Making use of MAZZOTTA DR Rates ==='

        INQUIRE (FILE='MAZZ.INP',EXIST=FILEEX)
        IF (.NOT. FILEEX) THEN
         PRINT *,'=== MAZZ.INP not found. Will use common file...'
         OPEN (35,FILE='/opt/codes/NOMAD/inp/common/MAZZ.INP',ERR=850)
        ELSE
         OPEN (35,FILE='MAZZ.INP',ERR=850)
        ENDIF

1435    READ (35,*,END=1434) NZZ,NST,(XX(J),J=1,8)

        IF (NZZ.NE.NUCCH.OR.NST.GT.NSPMAX) GOTO 1435

        DO J = 1,8
          DMAZZ(NST,J) = XX(J)
        ENDDO

        GOTO 1435

1434    CLOSE(35)

        FILEEX = .FALSE.
      ENDIF

****************************************************************
**** reading dielectronic rates from 'GUFAC.INP' ****

      IF (IABS(NDIREC).EQ.4) THEN

        INQUIRE (FILE='GUFAC.INP',EXIST=FILEEX)
        IF (.NOT. FILEEX) THEN
         PRINT *,'=== GUFAC.INP not found. Will use common file...'
         OPEN (35,FILE='/opt/codes/NOMAD/inp/common/GUFAC.INP',ERR=850)
        ELSE
         OPEN (35,FILE='GUFAC.INP',ERR=850)
        ENDIF

        PRINT *,"=== Making use of GU's DR Rates ==="
        PRINT *

c        OPEN (35,FILE='GUFAC.INP',ERR=850)
2435    READ (35,*,END=2434) NZZ,NEL,NDN,(XX(J),J=1,16)

        IF (NZZ.NE.NUCCH.OR.NEL.LT.NUCCH-NSPMAX+1
     *                  .OR.NEL.GT.NUCCH-NSPMIN+1) GOTO 2435

        DO J = 1,16
          GUFAC(NUCCH-NEL+1,NDN,J) = XX(J)
        ENDDO

        GOTO 2435

2434    CLOSE(35)

        FILEEX = .FALSE.
      ENDIF


****************************************************************
**** reading extra rates from 'EXTRA.INP' ****

      IF (NDEBUG.EQ.2) THEN

        OPEN (35,FILE='EXTRA.INP',ERR=900)

        JI = 1
        DO WHILE (.TRUE.)
          READ (35,*,END=1444) (EXTINP(JI,JK),JK=1,5)
          JI = JI + 1
        ENDDO

1444    CLOSE (35)
        NEXTRN = JI - 1

      ENDIF
**********************************************************
**** reading laser intensities rates from 'LASER.INP' ****

      INQUIRE (FILE='LASER.INP',EXIST=LASER)
      IF (LASER) THEN

c        PRINT *, '=== Adding laser pumping '

        OPEN (35,FILE='LASER.INP',ERR=950)

        JI = 1
        DO WHILE (.TRUE.)
          READ (35,*,END=1446) (ALASER(JI,JK),JK=0,8)
c --- converting eV to wavelengths (negative entry, FWHM is relative)
          IF (ALASER(JI,5).LT.0) THEN
            ALASER(JI,5) = 1D8/8065.5442/DABS(ALASER(JI,5))
            ALASER(JI,6) = ALASER(JI,5) * ALASER(JI,6)
          ENDIF
          JI = JI + 1
        ENDDO

1446    CLOSE (35)
        NLASTR = JI - 1
        IF (JI.EQ.1) LASER = .FALSE. ! no transitions in file LASER.INP
      ENDIF
**********************************************************
**** reading Planck distribution from 'PLANCK.INP' ****

	      npc = 0
            IF (PLANCK.GT.1D-20) THEN
               write(*,*) '===Reading about PLANCK distribution'
               INQUIRE (FILE='PLANCK.INP',EXIST=FILEEX)
c	       write(*,*) 'FILEEX',FILEEX 
               IF (FILEEX) THEN
                  OPEN (143,FILE='PLANCK.INP',STATUS='OLD')
c              write(*,*) 'npc',npc
                  DO
                    READ (143,*,IOSTAT=istat)  
                    IF (istat/=0) EXIT 
                    npc = npc + 1
                  ENDDO
c              write(*,*) npc
	         REWIND 143
                 DO i=1,npc
                    READ (143,300,IOSTAT=istat) Te_rad(i),Dil_fact(i) 
                    IF (istat/=0) EXIT 
	            write (*,*) 'Te_rad',Te_rad(i),'Dil_fact',Dil_fact(i) 
                 ENDDO
300              FORMAT(F6.1,1PD8.1)

              ELSE
	    
	        npc = 1
	        Dil_fact(1)= PLANCK
	        Te_rad(1)  = TEMPLN 
	        write (*,*) 'Te_rad',Te_rad(1),'Dil_fact',Dil_fact(1) 
            ENDIF
	    
710         CLOSE (143)
            ENDIF
	    

**********************************************************
**** reading parameters for a FB-continuum spectrum   ****

      IF (IFBSPR.GE.1) THEN

        OPEN (35,FILE='FBCONT.INP',ERR=1050)
        PRINT*,'=== Free-Bound Continuum generated...'
        READ (35,*,ERR=1050) FBELOW,FBEUPP,IFBPNT,IEFFI

        CLOSE (35)

      ENDIF

****************************************************
**** reading ionization kinematics coefficients ****
**** a-la D.H.SAMPSON (Phys.Rev., A34,986,1986) ****
**** from 'BCFP.INP'                            ****

      INQUIRE(FILE='bcfp.bin',EXIST=FILEEX)
      IF (.NOT.FILEEX) THEN
        OPEN (37,FILE='bcfp.bin',FORM='UNFORMATTED',ERR=610)
        OPEN (35,FILE='BCFP.INP',ERR=600)
c        READ (35,*)
c        READ (35,*)

        DO
          READ (35,*,END=1312,ERR=601) NRZ,NRL,NRZ1,NRU,BS1,BS2,BS3,BS4

          IF((NRZ1-NRZ).NE.1) 
     *      STOP 'ERROR in READIN: Check ion charges in BCFP.INP'
          IF (NRZ.GE.NSPMAX.OR.NRZ.LT.NSPMIN) CYCLE
          IF (NRL.LT.(-NATRM0(NRZ)).OR.NRU.LT.(-NATRM0(NRZ1)).
     *        OR.NRL.GT.(NTRM0(NRZ)+NATRM0(NRZ)).
     *        OR.NRU.GT.(NTRM0(NRZ1)+NATRM0(NRZ1))) CYCLE

          WRITE(37) NRZ,NRL,NRU,BS1,BS2,BS3,BS4
       
c ---- if ionization, then bs2+bs3+bs4 > 0; find the ionization limit of AI state
          IF (NRL.LT.0.AND.ABS(BS2)+ABS(BS3)+ABS(BS4).GT.1.D-20) THEN
            IF (NNION(NRZ,-NRL).EQ.0) NNION(NRZ,-NRL)=NRU
          ENDIF
          
        END DO

1312    CLOSE (35)
        CLOSE (37)

      ENDIF

      IF (NDDEP.LT.2) GOTO 90


*****************************************************
**** reading external time-dependent temperature ****
**** and electron/ion density from 'PARAM.INP'   ****

      OPEN (35,FILE='PARAM.INP',ERR=700)
      NDT=-1
      READ (35,*)

      DO KP=1,NPI
        READ (35,*,END=1412,ERR=1412) TIMEDP(KP),TEMPDP(KP),DENIDP(KP)
     *   ,DENEDP(KP),PCBEAM(KP),CNBEAM(KP),FWBEAM(KP),RADIDP(KP),XTR(KP)
        IF (KP.GT.1) THEN
          IF (TIMEDP(KP).LE.TIMEDP(KP-1)) THEN
            PRINT *,'Time(K+1) <= Time(K) for K =',KP
            STOP 'ERROR in PARAM.INP: wrong times'
          ENDIF
        ENDIF
        IF (PCBEAM(KP).GT.1.D0.AND.NDDEP.NE.3.AND.NDDEP.NE.5) THEN
          print*,'PCBEAM(KP) = ',PCBEAM(KP)
          STOP 'ERROR in PARAM.INP: beam/2M percentage > 1'
        ENDIF
        NDT=NDT+1
      ENDDO

      STOP 
     * 'ERROR: File PARAM.INP has more than NPI steps -- recompile...'
1412  IF (NDT.LT.1) 
     *  STOP 'ERROR in READIN: No time steps from PARAM.INP!!!'
      IF (NDDEP.GE.2) DENI = DENIDP(1)
      CLOSE(35)

90    CONTINUE

*****************************************************
****   start  adding NHIGHN high-n levels        ****

        DO J = NSPMIN,NSPMAX                       ! spectroscopic charge
          IF (NHIGHN(J).EQ.0) CYCLE
          IF (NHIGHN(J)+NTRM0(J).GT.NNTRMS-1) 
     *      NHIGHN(J) = NNTRMS-1-NTRM0(J)
          NTRM0(J) = NTRM0(J)+NHIGHN(J)
          NNCUR = NMIN(J)-1
          
          print*,' -------------'

          DO J1 = NTRM0(J)-NHIGHN(J)+1,NTRM0(J)
**** principal quantum number
            NNCUR = NNCUR+1
            ENRG0(J,J1) = PION(J)-J*J*RY/NNCUR/NNCUR

            DO
c            IF (ENRG0(J,J1).LT.ENRG0(J,NTRM0(J)-NHIGHN(J))) THEN
              IF (ENRG0(J,J1).LT.ENRG0(J,J1-1)) THEN
                PRINT *,' Energy for Z =',J,' n =',NNCUR,' is too small'
                PRINT *, 'ERROR: HIGH-N (energy is too small)...'
                ENRG0(J,J1) = ENRG0(J,J1) +
     *           1.10D0*(ENRG0(J,J1-1)-ENRG0(J,J1))
              ELSE
                EXIT
              ENDIF
            ENDDO

            WRITE (QNMB0(J,J1),'(''  extra n = '',I2.2)') NNCUR
            print '(a,I2,a,I4)','    :::    State added: n=',NNCUR,
     *          '   Level # =',J1

            NI0(J,J1) = NNCUR
            KSI0(J,J1) = 1
c            BSMP0(J,1,J1,1) = 1.D0
c            BSMP0(J,1,J1,2) = 0.D0
c            BSMP0(J,1,J1,3) = 0.D0
c            BSMP0(J,1,J1,4) = 0.D0
            
            WRITE(37) J,1,J1,1.,0.,0.,0

c            RR(J,1,J1,1) = -1.D0  ! for high-n states
            
            WRITE(38) J,1,J1,1,-1.,(0.,JQ=1,10)

            DEGN0(J,J1) = NNCUR*NNCUR*LAGGR(J)
          
            DO J2=1,J1-1           !  sum over lower levels

c ---- this will only work for nl-states in H-like argon, needed for O. Marchuk 2008

              IF (NUCCH.EQ.18.AND.J.EQ.NUCCH.AND.
     *                      J2.LT.NTRM0(J)-NHIGHN(J)+1) THEN
                READ(QNMB0(J,J2),'(5X,A1)') LTEMP
                LTMP = LANG(LTEMP)
                DE = ENRG0(J,J1)-ENRG0(J,J2)
                 
                CI0 = 
     *              -FNNL(NNCUR,NI0(J,J2),LTMP,DE,J)
c       print *,NNCUR,'-',NI0(J,J2),'*',LTMP,CI0(J,J1,J2)

              ELSE

                ANJ12 = NI0(J,J1) * NI0(J,J1)
                ANJ22 = NI0(J,J2) * NI0(J,J2)
                DELN = NI0(J,J1) - NI0(J,J2)
                SUMN = NI0(J,J1) + NI0(J,J2)
                PP = DELN*SUMN/ANJ12

**** Kramers's formula
c              CI0(J,J1,J2) = -1.96D0*
c     *         (J*J*RY/(ENRG0(J,J1)-ENRG0(J,J2)))**3      !Kramers
c     *         (1.D0/NI0(J,J2)**2-1.D0/NI0(J,J1)**2)**(-3.D0)      ! real Kramers
c              CI0(J,J1,J2) = CI0(J,J1,J2)/ANJ22/ANJ22/NI0(J,J2)
c              CI0(J,J1,J2) = CI0(J,J1,J2)/ANJ12/NI0(J,J1)
c              CI0(J,J1,J2) = CI0(J,J1,J2)/1.15                  ! my correction

**** Johnson's formula 
                  IF (NI0(J,J2).EQ.1) THEN
                  G0 = 1.133
                  G1 = -0.4059
                  G2 = 0.07014
                ELSE
                  G0 = 0.9935+0.2328/NI0(J,J2)-0.1296/ANJ22
                  G1 = -(0.6282-0.5598/NI0(J,J2)+0.5299/ANJ22)/NI0(J,J2)
                  G2 = (0.3887-1.181/NI0(J,J2)+1.470/ANJ22)/ANJ22
                ENDIF
                GX = 1.D0 - ANJ22/ANJ12
*** minus makes all radiative allowed from Rydberg states
                CI0 = -1.96*NI0(J,J2)/ANJ12/NI0(J,J1)/GX**3
     *                *(G0 + G1/GX + G2/GX/GX)

              ENDIF

**** Beigman formulas
c              XCF0(J,J1,J2,7) = 20
c              XCF0(J,J1,J2,1) = 8.797e-17/J**4/NJ22
c              XCF0(J,J1,J2,1) = XCF0(J,J1,J2,1)*0.7 ! my correction
c              XCF0(J,J1,J2,2) = (NI0(J,J2)*NI0(J,J1)/DELN)**3
c              XCF0(J,J1,J2,3) = J*J*RY/J**4
c              XCF0(J,J1,J2,4) = (2.D0*NI0(J,J2)/SUMN)**3
c              XCF0(J,J1,J2,5) = (1.D0-0.6D0/DELN)*(1.33D0+PP)
c              XCF0(J,J1,J2,6) = (1.D0-0.25D0/DELN)/NI0(J,J2)/PP

c 
c The above formulas are worse than a simple van-Regemorter... 
c
c              XCF0(J,J1,J2,7) = -1 
              WRITE (36,ERR=511) J,J2,J1,0,0,0,0,0,0,-1,CI0
            ENDDO
          ENDDO

          NMIN(J) = NNCUR+1  
        
**** from here NTRM0 includes the aggregate...
          IF (NAGGOUT.GT.0) NTRM0(J) = NTRM0(J) + 1
**** ...but not for the nucleus
          IF((NZ(J)-1).EQ.NUCCH) NTRM0(J) = 1

        ENDDO
            
****      end adding NHIGHN high-n levels        ****
*****************************************************

      DO K11=NSPMIN,NSPMAX

        DO K12=1,NTRM0(K11)-1
          ENRG(K11,K12) = ENRG0(K11,K12)
          QNMB(K11,K12) = QNMB0(K11,K12)
            NI(K11,K12) =   NI0(K11,K12)
          DEGN(K11,K12) = DEGN0(K11,K12)
        ENDDO

        DO K13=NTRM0(K11)+1,NTRM0(K11)+NATRM0(K11)
          ENRG(K11,K13) = ENRG0(K11,K13+NNTRMS-NTRM0(K11))
          QNMB(K11,K13) = QNMB0(K11,K13+NNTRMS-NTRM0(K11))
            NI(K11,K13) =   NI0(K11,K13+NNTRMS-NTRM0(K11))
          DEGN(K11,K13) = DEGN0(K11,K13+NNTRMS-NTRM0(K11))
        ENDDO

      ENDDO

      CLOSE(36)
      CLOSE(37)
      CLOSE(38)

      RETURN

 400  STOP 'ERROR in READIN: when opening IN1'
 410  STOP 'ERROR: Probably old IN1.INP...'
 500  STOP 'ERROR in READIN: when opening EXCIT.INP'
 511  STOP 'ERROR in READIN: when writing excit.bin'
 600  STOP 'ERROR in READIN: when opening BCFP.INP'
 601  STOP 'ERROR in READIN: when reading BCFP.INP'
 610  STOP 'ERROR in READIN: when opening bcfp.bin'
 700  STOP 'ERROR in READIN: when opening PARAM.INP'
 800  STOP 'ERROR in READIN: when opening RREC.INP'
 811  STOP 'ERROR in READIN: when writing rrec.bin'
 820  STOP 'ERROR in READIN: when opening RRRJ.INP'
 821  STOP 'ERROR in READIN: when opening EXCIH.INP'
 822  STOP 'ERROR in READIN: when opening excih.bin'
 823  STOP 'ERROR in READIN: when writing excih.bin'
 850  STOP 'ERROR in READIN: when opening MAZZ.INP'
 851  STOP 'ERROR in READIN: when opening GUFAC.INP'
 900  STOP 'ERROR in READIN: when opening EXTRA.INP'
 950  STOP 'ERROR in READIN: when opening LASER.INP'
1050  STOP 'ERROR in READIN: when opening/reading FBCONT.INP'

 274  PRINT 275,'ERROR in IN1.INP: Z=',NZC,' LEVEL=',J1
      STOP 'ERROR in IN1.INP'
 276  PRINT 275,'ERROR in IN1.INP: Z=',NZC,' LEVEL_auto=',J2
      STOP 'ERROR in IN1.INP'
 275  FORMAT(a,i3,a,i5)
1029  PRINT *,'Error in EXCIT.INP: ',NRZ,NRL,NRU
      STOP 

      END


************************************************************************

      SUBROUTINE QUASI

cccccccccccccccccccccccccc
**** Basic subroutine ****
cccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)
      EXTERNAL SVFI3B,SVFX,SVFRR,SVFMI,FCT,RANDFU,SVFPI


      INCLUDE 'param.inc'


      INTEGER ZI,ZIM,ZPROJ
      LOGICAL LOGTDP,LOGBM,LOGIPR,LOGELM,LASER,LRESCL,LRRRJ,LRAND
     * ,LAS_ON,FILEEX,LAS_CHNG,LAS_OLD,LASWASON,LSKIP
      CHARACTER QNMB*14,QNMB0*14,ANSW*1,FNAME1*18,FNAME2*18,LTEMP*1,FNAMER*12
     *          ,ELEM*2,FNAME3*18,ERRMSG*100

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
      DIMENSION NTRM(NIMIN:NIMAX),NTRM0(NIMIN:NIMAX),NATRM(NIMIN:NIMAX),
     *          NATRM0(NIMIN:NIMAX)
      DIMENSION PICOR(NIMIN:NIMAX),
     * PROBRR(NIMIN:NIMAX,NTRMS,NTRMS)
      DIMENSION PROBEX(NIMIN:NIMAX,NTRMS,NTRMS),PROBPEX(NIMIN:NIMAX,NTRMS,NTRMS)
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
     * KSIN0(NIMIN:NIMAX,NTRMS),DEGMOD(NIMIN:NIMAX,NTRMS)
     * ,NI0(NIMIN:NIMAX,NTRMS),LANG0(NIMIN:NIMAX,NTRMS),
     * LNTRMC(NIMIN:NIMAX),LOPT(NIMIN:NIMAX,NTRMS)
      DIMENSION ELOSS(NIMIN:NIMAX),RLOSS(NIMIN:NIMAX),ELEVLO(NDIM)
      DIMENSION CIBM(NIMIN:NIMAX,NTRMS)

      DIMENSION XCF(:,:,:),XCF0(:),ROBI(:,:),ROB3B(:,:),ROBRR(:,:),POPMAR(:),
     * PROBDC(:,:,:),PROBAI(:,:,:),OLDAMT(:,:,:),TAUNUL(:,:),RR(:,:,:,:),RR0(:),
     * COLEAV(:),TOTRAD(:),PROB2I(:,:),BSMP(:,:,:,:),BSMP0(:),PROBI(:,:,:),PROBPI(:,:,:),
     * PROB3B(:,:,:),EXCIH(:,:,:,:),CI(:,:),DRMS(:,:),ROBDR(:,:),DCAIM(:,:,:)
     * ,Te_rad(5),Dil_fact(5)

      EQUIVALENCE (POPLTE,COMP)

      COMMON /COMP/ COMP(NIMIN:NIMAX,NTRMS)
      COMMON /DATA0/ ENRG0,DEGMOD,KSI0,KSIN0
     *              ,NI0,LANG0,DEGN0,QNMB0
      COMMON /RREC/ 
     *  EXTRA(NIMIN:NIMAX,NTRMS),EXTRA0(NIMIN:NIMAX,NTRMS) 
     *       /RRCS/RXX(5),PH(6,0:5,5),NHYD,LHYD
     *       /NZ/ NUCCH,NZ,NMIN(NIMIN:NIMAX) 
     *       /PI/ PION,QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NATRM0,NTOTRM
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
      COMMON /CE/ PRAD,PICOR,PROBEX,PROBPEX,PROBRR,PROBDR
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
      COMMON /PLANCK/ TE_RAD,DIL_FACT,PLANCK,TEMPLN,npc
      COMMON /HEXC/ EHEAVY,COMCHX,HMASS,ZPROJ,IHEXC,LOPTU,LOPTL
      COMMON /RRNL/ RRNL(20,0:19,6),LRRRJ
      COMMON /QONLY/ FDEVSS,SCLION
      COMMON /ENEAR/ ENEAR
      COMMON /ELEM/ ELEM

c      DATA FCTRL/1.D0,1.D0,2.D0,6.D0,24.D0,120.D0,720.,5040.,40320.,
c     *   362880.,3628800.,39916800.,4.790016D+08,6.227020D+09,
c     *   8.717829D+10,1.307674D+12,2.092279D+13,3.556874D+14,
c     *   6.402373D+15,1.216451D+17,2.432902D+18/


      ALLOCATABLE FBSPCT(:),FBZ(:,:),FBABSP(:),FBABZ(:,:),POPMAR,COLEAV,TOTRAD,PROB2I,
     *            BSMP,BSMP0,RR,RR0,EXCIH,CI
      ALLOCATABLE XCF,XCF0,ROBI,ROB3B,ROBRR,ROBDR,PROBDC,PROBAI,OLDAMT,TAUNUL,PROBI,PROB3B,DRMS,
     *            DCAIM,PROBPI


        
        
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
        
! ------ reading populations from ltecorst1.dat
        
        IF (NAGGOUT.EQ.-2) THEN
          OPEN (19,FILE='ltecorst1.dat',ERR=1011)
          READ (19,*)
          DO 
            READ (19,*,ERR=1010,END=1010) KTMP1,KTMP2,KTMP3,TMP4
            POP(NMT(KTMP2,KTMP3)) = TMP4
            TOT = TOT + TMP4
          ENDDO
1010      CLOSE (19)

! ------ using normal initial populations
        ELSE
        
          DO K1 = NSPMIN,NSPMAX
            DO K2 = 1,NTOTRM(K1)
              K21 = K2
              IF (K2.GT.NTRM(K1)) K21 = K2 - NTRM(K1) + NNTRMS
              POP(NMT(K1,K2)) = COMP(K1,K21)
              TOT = TOT + POP(NMT(K1,K2))
            ENDDO
          ENDDO
        ENDIF
        
        IF (NDEBUG.EQ.9) THEN 
          POP = POP/TOT
          PRINT*,'--- Initial population renormalized ---'
		ELSE
          WRITE(*,'(/,A,1PE15.8)') ' TOT =', TOT
        ENDIF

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

        ! header for the intint.dat
        IF (WLLOW.LT.0.D0) THEN
          OPEN (26,FILE='intint.dat')
          OPEN (25,FILE='intintE.dat')
          WRITE (26,'(A,$)') '#     Time      '
          WRITE (25,'(A,$)') '#     Time      '
          DO
            READ (19,*,END=10,ERR=10) TMP1,TMP2,TMP3,TMP4,WL,TMP5
            IF (TMP1.EQ.0.D0) EXIT
            IF (DABS(WL).LT.DABS(WLLOW).OR.DABS(WL).GT.WLUPP) CYCLE
            ITOTLN = ITOTLN + 1
            IF (WL.LT.0.D0) THEN 
              WRITE (26,'(1X,F10.6,A,$)') DABS(WL),'_'
              WRITE (25,'(1X,1PE14.7,$)') 1D8/DABS(WL)/8065.5442
              IINTLN = IINTLN + 1
c            INTFND = 1
            ENDIF
          ENDDO
10        PRINT '(A,F14.6,2X,I6,2X,I6)','== Last WL and #lines from SPECTR.INP: ',
     *       DABS(WL),ITOTLN,IINTLN
		  WRITE (26,*) ' '
          WRITE (25,*) ' '
        ENDIF

        CLOSE (19)

      ENDIF

**********************************************************
*************           Main DO-loop           ***********
**********************************************************

      DO K=1,NDT
      
      PRINT '(/,A,/)', ' ############################################## '
      WRITE (*,'(A27,i7,a4,i7)') ' +++ MAIN LOOP +++ Step No. ',K,' of ',NDT

      IRUN = 0
      LSKIP    = .FALSE.

      ENEAR = 1.E30

      ALLOCATE(PROBI(NIMIN:NIMAX,NTRMS,NTRMS),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('PROBI',IFLAG,ERRMSG)
      ALLOCATE(COLEAV(NDIM),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('COLEAV',IFLAG,ERRMSG)
      ALLOCATE(PROBDC(NIMIN:NIMAX,NTRMS,NATRMS),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('PROBDC',IFLAG,ERRMSG)
      ALLOCATE(TOTRAD(NDIM),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('TOTRAD',IFLAG,ERRMSG)
      ALLOCATE(PROBAI(NIMIN:NIMAX,NTRMS,NATRMS),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('PROBAI',IFLAG,ERRMSG)


      IF (NOPAC.NE.0) THEN 
        ALLOCATE(TAUNUL(NIMIN:NIMAX,NTRMS*(NTRMS-1)/2),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('TAUNUL',IFLAG,ERRMSG)
        TAUNUL = 0.D00
      ENDIF
      
c      IF (LASER.OR.PLANCK.GT.1.D-20) THEN
        ALLOCATE(PROBPI(NIMIN:NIMAX,NTRMS,NTRMS),STAT=IFLAG,ERRMSG=ERRMSG)
          CALL CHALL('PROBPI',IFLAG,ERRMSG)
c      ENDIF

      IF(K.EQ.NDT) KIPR = 1
      LOGIPR = ((K-1)/KIPR)*KIPR .NE. K-1
      IF((K.EQ.NDT.AND.IPR.EQ.6).OR.IPR.EQ.7) LOGIPR = .FALSE.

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
         PT2  = DABS(PT2A)  +  PT2B*T +  PT2C*T*T
         BC   = BCA   +   BCB*T +   BCC*T*T
         BFW  = BFWA  +  BFWB*T +  BFWC*T*T
         BP   = BPA   +   BPB*T +   BPC*T*T

        CASE(1)
         TEV  = TEA+TEB*T+TEC*T*T
         ADEN = DENA/(DENB+DENC*T+DEND*T*T)
         EDCN = EDENA/(EDENB+EDENC*T+EDEND*T*T)
         TEV2 = TEV2A+TEV2B*T+TEV2C*T*T
         PT2  = DABS(PT2A)+PT2B*T+PT2C*T*T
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
      IF (BP.LT.-1D-15) PRINT 2500, DABS(BP)*100,BC,BFW
      IF (PT2.GT.1D-15) PRINT 260, PT2*100,TEV2

250   FORMAT 
     *  (' ******************************************************** ',
     *   /,' *** ',1PE10.3,
     *   ' RECT Beam is ON at ',0P,F7.0,' and FW ',F7.0,/,
     *   ' ******************************************************** ')
2500  FORMAT 
     *  (' ######################################################## ',
     *   /,' *** ',F9.5,
     *   '% GAUSS Beam is ON at ',0P,F7.0,' and FW ',F7.0,/,
     *   ' ******************************************************** ')
260   FORMAT (' *** ',F9.5,'% 2nd Maxw is ON at ',0P,F7.0)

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
c     *   .OR.NDEBUG.EQ.-1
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
     *             RADIUS,NEXCL,NDDEP,TEV2,PT2,PT2A,0)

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

      PROBPEX=0.D0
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

       NSPCMIN = NSPMIN
      DO L1=NSPMIN,NELMAX
       LNTRMC(L1)=0
       LGR = NTRM(L1)
       CALL AGGR(NMIN(L1),NMAX(L1),NTRM(L1),NATRM(L1),PION(L1)
     *      ,EI1(L1),L1,POP,NAGNAG(L1),DEIT(L1),DEB,NSPCMIN)
       IF(EI1(L1).LT.0.D0) THEN
          NSPCMIN = NSPCMIN+1
       ENDIF
       IF(NAGGROUT.EQ.1) RETURN

       CALL TOTDIM(NSPCMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT)

       IF (NTRM(L1).NE.LGR) LNTRMC(L1)=1    ! LNTRMC is 1 when number of states changes

      END DO
      NSPMIN = NSPCMIN
      WRITE(*,'(A,I3)') 'Current NSPMIN: ', NSPMIN

      IF (K.EQ.1) THEN 
        WRITE (14,'(a,100(5X,A2,A1,I2.2,6X))') "#   Time       ",
     *    (ELEM,'_',NP1, NP1=NSPMIN,NSPMAX)
        WRITE (23,'(a,100(2(5X,A3,I2.2,6X)))') "#   Time       ",
     *    ('el_',NP1,'rl_',NP1, NP1=NSPMIN,NSPMAX)
        WRITE (13,'(a,100(4X,A2,A2,A1,I2.2,5X))') "#   Time       ",
     *    ('gs',ELEM,'_',NP1, NP1=NSPMIN,NSPMAX)
      ENDIF

*** now process rates etc.

      ALLOCATE(BSMP(NIMIN:(NSPMAX-1),NTRMS,NTRMS,4),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('BSMP',IFLAG,ERRMSG)
      ALLOCATE(BSMP0(4),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('BSMP0',IFLAG,ERRMSG)

      BSMP0 = 0.E0
      BSMP  = 0.E0
      
      OPEN(37,FILE='bcfp.bin',FORM='UNFORMATTED')
      DO
        READ(37,ERR=2247,END=2248) NRZ,NRL,NRU,(BSMP0(JB4),JB4=1,4)
c        print*,NRZ,NRL,NRU
c --- analyzing all stuff
        IF (NRZ .LT. NSPMIN.OR.NRZ.GE.NSPMAX) CYCLE
        IF (NRL.GT.NTRM(NRZ).AND.NRL.LE.NTRM0(NRZ)) CYCLE
        IF (NRU.GT.NTRM(NRZ+1).AND.NRU.LE.NTRM0(NRZ+1)) CYCLE
        IF (NRL.LT.0) NRL = NTRM(NRZ) - NRL
        IF (NRU.LT.0) NRU = NTRM(NRZ+1) - NRU
        DO JB4=1,4
          BSMP(NRZ,NRU,NRL,JB4) = BSMP0(JB4)
        ENDDO

      ENDDO
2248  CLOSE(37)

      DEALLOCATE(BSMP0,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('BSMP0',IFLAG,ERRMSG)

      DO 251 L1=NSPMIN,NELMAX

         NIcut0 = MAXVAL(NI0(L1,1:NTRM(L1)))
         LIcut0 = 0
         itemp = 0
         a = 0.09*EDEN**0.1667D0/TEV**0.5
         x = (1.D0+a)**3.15

       DO J2 = 1, NTRM(L1)
          IF (NI0(L1,J2) == NIcut0) itemp = LANG0(L1,J2)
          IF (LIcut0 < itemp) LIcut0 = itemp
       END DO
       WRITE (12,'(a,I2,a,I3,a,I2)') 'ZI=',L1,' NIcut=', NIcut0,' LIcut=', LIcut0 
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
         RADORB = BOHR*0.5*(3*NI0(L1,L21)**2-LANG0(L1,L21)*(LANG0(L1,L21)+1))/L1
         RS1 = 0.620D0*(1/ADEN)**0.333
 
         DEGMOD = 1.D0
 
c         IF (RADORB .GE. RS1) THEN
c           DEGMOD(L1,L2) = 1/(1.D0 +3.4D0*(RADORB/RS1))
c         END IF


! let's do statweight reduction the same for both normal autoionizing

         IF (RADORB .GE. DEB/2.D0) THEN
           DEGMOD(L1,L2) =  DEXP(1.D0 - (2.D0*RADORB/DEB))
         ELSE
           DEGMOD(L1,L2) = 1.D0
         ENDIF
         
c          IF (L2 > NTRM(L1)) THEN
c             IF (NI0(L1, L21) > NIcut0 .OR. (NI0(L1, L21) == NIcut0
c     *        .AND. LANG0(L1,L21) > LIcut0)) THEN
cc     *        .AND. LIcut0 < NIcut0-1)) THEN
c               itemp = NI0(L1,L21)
c
c               IF (itemp <= 3) THEN
c                  pq = 1.D0
c               ELSE
c                  pq = 5.333*itemp/(itemp+1)**2
c               ENDIF
c               beta = 8.3D+14*pq*ZMEAN**3/(itemp**4*EDEN**0.6667)
c               f = 0.1402D0*(x+4.0*(L1-1)*a**3.D0)*beta**3.D0/(1.D0+0.1285*x*beta**1.5)
c               DEGMOD(L1,L2) = f/(1.D0+f)
c             ELSE
c               DEGMOD(L1,L2) = 1.D0
c             ENDIF
c         ENDIF
          
         DEGN(L1,L2) = DEGN0(L1,L21) * DEGMOD(L1,L2)

         KSI(L1,L2)  = KSI0(L1,L21)

         KSIN(L1,L2) = KSIN0(L1,L21)
         NI(L1,L2)   = NI0(L1,L21)
         QNMB(L1,L2) = QNMB0(L1,L21)
c         write (*,*) 'QNMB',QNMB(L1,L2),'OP', DEGMOD(L1,L2),'gi0', DEGN0(L1,L21)
         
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

259   FORMAT (/,'+++++ CURRENT Total Number of States =',I6,/)
258   FORMAT (/,'Time =',1PE15.8,
     *        ' +++++ CURRENT Total Number of States =',I6,/)

*** setting dimensions for working array
      NWORK=12*NDIM1+NDIM1**2+50

*** printout of cross sections (rates for DR) ***
c      IF(NCROSS.EQ.1.AND.K.EQ.1) CALL CSOUT(NAGNAG,CIAG)
      IF(NCROSS.EQ.1.AND.K.EQ.1) print*,'No more printout for you......'
      
      IF (IFBSPR.GE.1) THEN
        DFBENR = (FBEUPP - FBELOW)/IFBPNT

c --- allocate free-bound spectrum array

        ALLOCATE (FBSPCT(0:IFBPNT),STAT=IFLAG,ERRMSG=ERRMSG) 
        CALL CHALL('FBSPCT',IFLAG,ERRMSG)
        FBSPCT = 0.D0

        ALLOCATE (FBZ(NDIM,0:IFBPNT),STAT=IFLAG,ERRMSG=ERRMSG) 
        CALL CHALL('FBZ',IFLAG,ERRMSG)
        FBZ = 0.D0

        ALLOCATE (FBABSP(0:IFBPNT),STAT=IFLAG,ERRMSG=ERRMSG) 
        CALL CHALL('FBABSP',IFLAG,ERRMSG)
        FBABSP = 0.D0

        ALLOCATE (FBABZ(NDIM,0:IFBPNT),STAT=IFLAG,ERRMSG=ERRMSG) 
        CALL CHALL('FBABZ',IFLAG,ERRMSG)
        FBABZ = 0.D0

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


      ALLOCATE(PROB3B(NIMIN:NIMAX,NTRMS,NTRMS),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('PROB3B',IFLAG,ERRMSG)
      PROB3B = 0.D0
      PROBPI = 0.D0
      
      DO ZI = NSPMIN,NSPMAX-1
        IF (IREC.EQ.10) EXIT
        IF (ZI.EQ.NELMAX.AND.LOGELM) EXIT
        
       DO IL = 1,NTOTRM(ZI)
          IF (IREC.EQ.12.AND.IL.GT.1) EXIT   ! <--- exclude ionization 
                                     ! <--- FROM excited states
c          IF (DEGN(ZI,IL) < 1.D-2) CYCLE  !exclude states with zero statistical weights
          IF (NDEBUG.EQ.-3.AND.IL.GT.NTRM(ZI)) EXIT   ! <----- exclude ionization from autoionizing states                                   

          DO IU = 1,NTOTRM(ZI+1)  ! <-------- IMPORTANT POINT !!!!!!!!!!!!
            IF (IREC.EQ.13.AND.IU.GT.1) EXIT   ! <--- exclude ionization 
                                          ! <--- INTO excited states
            IF (IREC.EQ.11.AND.BSMP(ZI,IU,IL,1).LT.0.D0) CYCLE
c            IF (DEGN(ZI,IU) < 1.D-2) CYCLE  !exclude states with zero statistical weights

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
		        PROBPI(ZI,IU,IL)  = 0.D0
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

			IF (SCLION.GT.0.D0) PROBI(ZI,IU,IL)=PROBI(ZI,IU,IL)*SCLION


            COLEAV(NMT(ZI,IL)) = COLEAV(NMT(ZI,IL)) + PROBI(ZI,IU,IL)

****  3-Body Recombination  ****
            IF (IREC.EQ.2.OR.IREC.EQ.4.OR.IREC.EQ.6.OR.IREC.EQ.10)
     *        GOTO 32
            XLIM1 = 0.01D0
            IX = 1
            PROB3B(ZI,IU,IL)=EDEN*RATES(XLIM1,UPPLIM(UIL,TEV)/2!*2
     *       ,'3B-RECOMB','SVFI3B',LOGBM)
            IF (LRAND) PROB3B(ZI,IU,IL) = PROB3B(ZI,IU,IL) * RANI3B

			IF (SCLION.GT.0.D0) PROB3B(ZI,IU,IL)=PROB3B(ZI,IU,IL)*SCLION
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

        ALLOCATE(DRMS(NSPMIN:NSPMAX,NTRMS),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('DRMS',IFLAG,ERRMSG)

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
c        READ(37,*) IZI
c         IF (IZI.LT.NSPMIN.OR.IZI.GT.NSPMAX-1) STOP 'Wrong Z in dc_aim_sc.inp'
c        ALLOCATE(DCAIM(IZI:IZI,NTOTRM(IZI+1),(NTRM(IZI)+1):NTOTRM(IZI)),STAT=IFLAG)

        ALLOCATE(DCAIM(NIMIN:NIMAX,NTRMS,-NATRMS:-1),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('DCAIM',IFLAG,ERRMSG)

        DCAIM = 1.0
        DO
          READ(37,*,END=5574) IZI,INI2,INI3,DC1
          IF (IZI.LT.NSPMIN.OR.IZI.GT.NSPMAX-1) STOP 'Wrong Z in dc_aim_sc.inp'
c          DCAIM(IZI,INI3,NTRM(IZI)-INI2) = DC1
          DCAIM(IZI,INI3,INI2) = DC1
        ENDDO
      ENDIF

5574  CLOSE (37)

      IF (IREC.EQ.3.OR.IREC.EQ.5.OR.IREC.EQ.6.OR.IREC.EQ.7.OR.IREC.EQ.10) GOTO 5576


      CALL DO_TIME('',0)
      PRINT '(A,$)',' !!! Autoionization/Dielectronic capture...'


      DO ZI = NSPMIN,NSPMAX-1
        IF (NATRM(ZI).EQ.0) CYCLE
        DO IL = NTRM(ZI)+1,NTOTRM(ZI)
c          IF (DEGN(ZI,IL) < 1.D-2) CYCLE  !exclude states with zero statistical weights
          DO IU = 1,NTOTRM(ZI+1)
c          IF (DEGN(ZI+1,IU) < 1.D-2) CYCLE  !exclude states with zero statistical weights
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
c                PROBDC(ZI,IU,IL-NTRM(ZI)) = PROBDC(ZI,IU,IL-NTRM(ZI))*DCAIM(ZI,IU,IL)/BSMP(ZI,IU,IL,1)
                PROBDC(ZI,IU,IL-NTRM(ZI))=PROBDC(ZI,IU,IL-NTRM(ZI))*DCAIM(ZI,IU,NTRM(ZI)-IL)
     *                   /BSMP(ZI,IU,IL,1)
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

      DEALLOCATE(BSMP,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('BSMP',IFLAG,ERRMSG)

      IF (ALLOCATED(DRMS))  THEN 
        DEALLOCATE(DRMS,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('DRMS',IFLAG,ERRMSG)
      ENDIF
      IF (ALLOCATED(DCAIM)) THEN
        DEALLOCATE(DCAIM,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('DCAIM',IFLAG,ERRMSG)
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

      ALLOCATE(RR(NIMIN:(NSPMAX-1),NTRMS,NTRMS,5),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('RR',IFLAG,ERRMSG)

      ALLOCATE(RR0(5),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('RR0',IFLAG,ERRMSG)

      RR0 = 0.D0
      RR  = 0.D0
      
      OPEN(38,FILE='rrec.bin',FORM='UNFORMATTED')
      DO
        READ(38,ERR=2251,END=2250) NRZ,NRL,NRU,(RR0(JA),JA=1,5)
        IF (NRZ.LT.NSPMIN.OR.NRZ.GE.NSPMAX) CYCLE        
        IF (NRL.GT.NTRM(NRZ).AND.NRL.LE.NTRM0(NRZ)) CYCLE
        IF (NRU.GT.NTRM(NRZ+1).AND.NRU.LE.NTRM0(NRZ+1))CYCLE
        IF (NRL.LT.0) NRL = NTRM(NRZ) - NRL
        IF (NRU.LT.0) NRU = NTRM(NRZ+1) - NRU
        DO JA=1,5
          RR(NRZ,NRU,NRL,JA) = RR0(JA)
        ENDDO
      ENDDO
      
2250  CLOSE(38)

      DEALLOCATE(RR0,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('RR0',IFLAG,ERRMSG)



 237  CONTINUE
      XLIM1 = 0.001D0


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
          IF (IL.GT.NTRM(ZI)) THEN
              EI = ENRG1(ZI,1) + ENRG(ZI+1,IU) - ENRG(ZI,IL)
          ENDIF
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

c        write (18,*) 'a3',zi,iu,il,RR(ZI,IU,IL,1)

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

1144      IF (IFBSPR.GE.1) THEN 
            IF (IFBSPR.EQ.99 .OR. K.EQ.NDT .OR.
     *       (IFBSPR.GE.2.AND.K.EQ.(K/IFBSPR)*IFBSPR)) THEN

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
                TMP1 = 1.602D-19 * EDEN * FBENRG * SVFRR(FBENRG-EI) ! J/s/cm3/eV Nooo! since svf is cm3/s/eV, it should be J/s/eV
                FBZ(NMT(ZI+1,IU),KFB) = FBZ(NMT(ZI+1,IU),KFB) + TMP1
              ENDDO
  
              IX = -1    ! make SVFRR photoionization
              DO KFB = 0,IFBPNT
                FBENRG = FBELOW + DFBENR*KFB
                IF (EI.GT.FBENRG) CYCLE
                TMP1 =  (1-DEXP(-FBENRG/TEV))*SVFRR(FBENRG-EI) ! cm2 
!Factor(1-exp(-hnu/Te) accounts for absoption and stimulated emission.  
                FBABZ(NMT(ZI,IL),KFB) = FBABZ(NMT(ZI,IL),KFB) + TMP1
              ENDDO
              IX = 0   ! return SVFRR to photorecombination
          
            ENDIF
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
                PROBPI(ZI,IU,IL) = ALASINT*SVFRR(ENLAS-EI)/FRQNCY/HPLNCK 
! here SVFRR is PHOTOIONIZATION cross section
                IX = 0   ! return SVFRR to photorecombination
              ENDIF
            ENDDO
          ENDIF


********************Photoionization by external field***********
            IF (PLANCK.GT.1D-20) THEN
              IX =-1    ! make SVFRR photoionization
c	      PROBI(ZI,IU,IL) = PROBI(ZI,IU,IL) + SVFPI(EI)
              PROBPI(ZI,IU,IL) =  RATES(EI,UPPLIM(EI,TEV),'Photo-ion','SVFPI',LOGBM)
c              write(*,*) IL,IU,SVFPI(EI),SVFPI(2*EI),RATES(EI,UPPLIM(EI,TEV),
c     *       'Photo-ion','SVFPI',LOGBM)
                IX = 0   ! return SVFRR to photorecombination
            ENDIF

**************************************************************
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

      DEALLOCATE(RR,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('RR',IFLAG,ERRMSG)


      CALL DO_TIME('',0)

*^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
      PRINT '(A,$)',' !!! Radiative/(De)Excitation...'

*** preparing arrays for exc/dexc/rad


      ALLOCATE(CI(NIMIN:NIMAX,NTRMS*(NTRMS-1)/2),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('CI',IFLAG,ERRMSG)
      CI = 0.D0

      ALLOCATE(XCF(NIMIN:NIMAX,NTRMS*(NTRMS-1)/2,7),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('XCF',IFLAG,ERRMSG)
      XCF = 0.D0

      ALLOCATE(XCF0(8),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('XCF0',IFLAG,ERRMSG)
      XCF0 = 0.D0
      
      INQUIRE(FILE='excit.bin',size=NNY)
      IF (NNY.NE.0) THEN
        OPEN(36,FILE='excit.bin',FORM='UNFORMATTED')
        DO
          READ(36,END=2246,ERR=2245) NRZ,NRL,NRU,(XCF0(JA),JA=1,8)
          IF( NRZ .LT. NSPMIN.OR.NRZ.GT.NSPMAX) CYCLE 
          IF (NRL.GT.NTRM(NRZ).AND.NRL.LE.NTRM0(NRZ)) CYCLE
          IF (NRU.GT.NTRM(NRZ).AND.NRU.LE.NTRM0(NRZ)) CYCLE
          IF (NRL.LT.0) NRL = NTRM(NRZ) - NRL
          IF (NRU.LT.0) NRU = NTRM(NRZ) - NRU
          
          NIDXX = NIDX(NTRMS,NRU,NRL)
          CI(NRZ,NIDXX) = XCF0(8)
          DO NXC=1,7
            XCF(NRZ,NIDXX,NXC)=XCF0(NXC)
          ENDDO
          
        ENDDO
      ENDIF
2246  CLOSE(36)

      IF(IHEXC.EQ.1) THEN
        INQUIRE (FILE='excih.bin',EXIST=FILEEX)
        IF (FILEEX) THEN
          ALLOCATE(EXCIH(NIMIN:NIMAX,NTRMS,NTRMS,5),STAT=IFLAG,ERRMSG=ERRMSG)
          CALL CHALL('EXCIH',IFLAG,ERRMSG)
          
          OPEN(39,FILE='excih.bin',FORM='UNFORMATTED')
          DO
            READ(39,END=2252) N1,N2,N3,(EXCIH(N1,N3,N2,J),J=1,5)
          ENDDO
2252      CONTINUE
        ENDIF
      ENDIF

      DEALLOCATE(XCF0,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('XCF0',IFLAG,ERRMSG)

*^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

*****************************************************************
***   PROBABILITIES OF RADIATIVE AND COLLISIONAL TRANSITIONS ****
***   (Z,IL)  <---->  (Z,IU)                                 ****
***   IL IS USED TO DENOTE LOWER LEVEL,                      ****
***   IU IS USED TO DENOTE UPPER LEVEL                       ****
***   PRAD(*,*), PROBEX(*,*), PROBDX(*,*),PROBPEX(*,*)       ****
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

        

**** while TOTAL ION population is very small, ignore changes
**** in excitation rates (just for speed)
c       IF (K.GE.2.AND.DABS(POPT(ZI)).LT.1D-25) CYCLE
       IF (NTRM0(ZI).EQ.1.AND.NATRM0(ZI).EQ.0) CYCLE

       DO IL=1,NTOTRM(ZI)-1
         DO IU=IL+1,NTOTRM(ZI)

           IF (IL.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) THEN
             PROBEX(ZI,IL,IU) = 0.D0
             PROBEX(ZI,IU,IL) = 0.D0
             PRAD(ZI,NIDX(NTRMS,IU,IL)) = 0.D0
             CYCLE
           ENDIF
	   
	   
**** rescaling (de)ex of non-aggr for constant temperature ****
           IF (LRESCL) THEN
             PROBEX(ZI,IL,IU) = PROBEX(ZI,IL,IU) * COF
             PROBEX(ZI,IU,IL) = PROBEX(ZI,IU,IL) * COF
           ELSE 
             PROBEX(ZI,IL,IU) = 0.D0
             PROBEX(ZI,IU,IL) = 0.D0
             PRAD(ZI,NIDX(NTRMS,IU,IL)) = 0.D0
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
c           IF (IREC.EQ.15.OR.NCROSS.EQ.7) THEN    ! pure LTE if NCROSS = 7
           IF (IREC.EQ.15) THEN    ! pure LTE if NCROSS = 7
             PROBEX(ZI,IL,IU) = 0.D0
           ELSE
             PROBEX(ZI,IL,IU) = EDEN*RATES(0.d0,UPPLIM(DELE,TEV),
     *        'DE-EXCIT','SVFX',LOGBM)
c           WRITE (*,*) 'ZI=', ZI,'Il=', IL,'IU=',IU,'dexc',PROBEX(ZI,IL,IU)
     
c ---------- adding protons w/ vReg for tokamaks!
             IF (NDEBUG.EQ.-8.AND.CIC.LT.0.D0) THEN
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

c           IF (IREC.EQ.15.OR.NCROSS.EQ.7) THEN
           IF (IREC.EQ.15) THEN
             PROBEX (ZI,IU,IL) = 0.D0
           ELSE
             PROBEX (ZI,IU,IL) = EDEN*RATES(DELE,UPPLIM(DELE,TEV),
     *        'EXCIT','SVFX',LOGBM)
c           WRITE (*,*) 'ZI=', ZI,'Il=', IL,'IU=',IU,'exc',PROBEX (ZI,IU,IL)

c ---------- adding protons w/ vReg for tokamaks!
             IF (NDEBUG.EQ.-8.AND.CIC.LT.0.D0) THEN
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
             PROBPEX (ZI,IU,IL) = ALASINT*4.34D7*DELE*DELE*DABS(CIC)*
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
             PRAD(ZI,NIDX(NTRMS,IU,IL)) =(DEGMOD(ZI,IU)/DEGMOD(ZI,IL))* 
     *       4.34D7*DELE*DELE*DEGN(ZI,IL)*DABS(CIC)/DEGN(ZI,IU)*GT0
c            PRAD(ZI,NIDX(NTRMS,IU,IL)) = 
c     *       4.34D7*DELE*DELE*DEGN(ZI,IL)*DABS(CIC)/DEGN(ZI,IU)*GT0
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
              PLDIST=0.D0
              DO i=1,npc
                PLDIST = PLDIST + Dil_fact(i)/(DEXP(DELE/Te_rad(i))-1.D0)
c               WRITE(*,*)Te_rad,Dil_fact,PLDIST 
              ENDDO
c           PROBEX (ZI,IU,IL) = PROBEX (ZI,IU,IL) + 
c     *       PRAD(ZI,NIDX(NTRMS,IU,IL))*DEGN(ZI,IU)/DEGN(ZI,IL) * PLDIST
           PROBPEX (ZI,IU,IL) = PRAD(ZI,NIDX(NTRMS,IU,IL))
     *                          *DEGN(ZI,IU)/DEGN(ZI,IL) * PLDIST
           PRAD(ZI,NIDX(NTRMS,IU,IL)) = PRAD(ZI,NIDX(NTRMS,IU,IL)) * (1.D0 + PLDIST)
         ENDIF

c         if(zi.eq.48.and.il.eq.1.and.iu.eq.2) print*,'+++e ',PRAD(ZI,NIDX(NTRMS,IU,IL))
c         IF (PLANCK.GT.1D-20) THEN
c           PLDIST = 1.D0/(DEXP(DELE/TEMPLN)-1.D0)
c           PROBEX (ZI,IU,IL) = PROBEX (ZI,IU,IL) + 
c     *       PRAD(ZI,NIDX(NTRMS,IU,IL))*DEGN(ZI,IU)/DEGN(ZI,IL) * PLANCK * PLDIST
c           PRAD(ZI,NIDX(NTRMS,IU,IL)) = PRAD(ZI,NIDX(NTRMS,IU,IL)) * (1.D0 + PLANCK*PLDIST)
c         ENDIF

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
!           IF (NOPAC.NE.0.AND.ITPR(ZI,IU1).GT.0) THEN   ! only for opacity calculations
!             WRITE (NFILEV(ZI,IU1),'(2X,A14,8X,$)') QNMB(ZI,IL)
!           ENDIF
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

      IF (NOPAC.GT.0.AND.K.GT.1) THEN 
        DEALLOCATE(OLDAMT,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('OLDAMT',IFLAG,ERRMSG)
      ENDIF

      DEALLOCATE(XCF,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('XCF',IFLAG,ERRMSG)
      DEALLOCATE(CI,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('CI',IFLAG,ERRMSG)

      IF(IHEXC.EQ.1.AND.ALLOCATED(EXCIH)) THEN
        DEALLOCATE(EXCIH,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('EXCIH',IFLAG,ERRMSG)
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
     *   AMAT(NMT(ZI+1,I1),NMT(ZI,I)) + DEGMOD(ZI+1,I1)*PROBI(ZI,I1,I) + 
     *          DEGMOD(ZI+1,I1)*PROBPI(ZI,I1,I)

         AMAT(NMT(ZI,I),NMT(ZI,I)) = 
     *   AMAT(NMT(ZI,I),NMT(ZI,I)) - DEGMOD(ZI+1,I1)*PROBI(ZI,I1,I) - 
     *      DEGMOD(ZI+1,I1)*PROBPI(ZI,I1,I)

         AMAT(NMT(ZI,I),NMT(ZI+1,I1)) =
     *   AMAT(NMT(ZI,I),NMT(ZI+1,I1)) + DEGMOD(ZI+1,I1)*PROB3B(ZI,I1,I) 
     *     + DEGMOD(ZI+1,I1)*PROBRR(ZI,I1,I)

         AMAT(NMT(ZI+1,I1),NMT(ZI+1,I1)) =
     *   AMAT(NMT(ZI+1,I1),NMT(ZI+1,I1)) - DEGMOD(ZI+1,I1)*PROB3B(ZI,I1,I) 
     *     - DEGMOD(ZI,I)*PROBRR(ZI,I1,I)
**** AUTOIONIZATION + DIELECTRONIC CAPTURE ****
         IF (I.GT.NTRM(ZI)) THEN
           AMAT(NMT(ZI+1,I1),NMT(ZI,I)) = 
     *     AMAT(NMT(ZI+1,I1),NMT(ZI,I)) + DEGMOD(ZI+1,I1)*PROBAI(ZI,I1,I-NTRM(ZI))

           AMAT(NMT(ZI,I),NMT(ZI,I)) = 
     *     AMAT(NMT(ZI,I),NMT(ZI,I)) - DEGMOD(ZI+1,I1)*PROBAI(ZI,I1,I-NTRM(ZI))

           AMAT(NMT(ZI,I),NMT(ZI+1,I1)) =
     *     AMAT(NMT(ZI,I),NMT(ZI+1,I1)) + DEGMOD(ZI+1,I1)*PROBDC(ZI,I1,I-NTRM(ZI))

           AMAT(NMT(ZI+1,I1),NMT(ZI+1,I1)) =
     *     AMAT(NMT(ZI+1,I1),NMT(ZI+1,I1)) - DEGMOD(ZI+1,I1)*PROBDC(ZI,I1,I-NTRM(ZI))

         ENDIF
        ENDDO

617     DO J=I+1,NTOTRM(ZI)

**** EXCITATION + DE-EXCITATION + RADIATIVE DECAY ****

         AMAT(NMT(ZI,I),NMT(ZI,J)) = DEGMOD(ZI,J)*PROBEX(ZI,I,J) + DEGMOD(ZI,I)*
     *                               PRAD(ZI,NIDX(NTRMS,J,I))

         AMAT(NMT(ZI,J),NMT(ZI,J)) = 
     *   AMAT(NMT(ZI,J),NMT(ZI,J)) - DEGMOD(ZI,J)*PROBEX(ZI,I,J)
     *                     - DEGMOD(ZI,I)*PRAD(ZI,NIDX(NTRMS,J,I))

         AMAT(NMT(ZI,J),NMT(ZI,I)) = DEGMOD(ZI,J)*PROBEX(ZI,J,I)+
     *                              DEGMOD(ZI,I)*PROBPEX(ZI,J,I)

         AMAT(NMT(ZI,I),NMT(ZI,I)) = 
     *   AMAT(NMT(ZI,I),NMT(ZI,I)) - DEGMOD(ZI,J)*PROBEX(ZI,J,I)-
     *                              DEGMOD(ZI,I)*PROBPEX(ZI,J,I)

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

  
      IF (NOPAC.GT.0.AND.K.LT.NDT) THEN

        ALLOCATE(OLDAMT(NIMIN:NIMAX,NTRMS,NTRMS),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('OLDAMT',IFLAG,ERRMSG)
        OLDAMT = 0.D0
	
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
      IF ((NCROSS.GE.2.AND.K.EQ.1) .OR. NCROSS.EQ.6 .OR. NCROSS.EQ.7) GOTO 85
      
 99   IFAIL = -1
      PRINT '(a,/,a,i4,a,i6,a,/)',
     *   '-------------------------------------',
     *   "  ---  Step No.",k," of ",ndt,"..."
      TOTIN = 0.D0
      DO KQ = 1,NDIM1
       TOTIN = TOTIN+POP(KQ)
      END DO

**************************************************
485   CONTINUE
      T=T*SCL                    ! Scaling times
      TEND=TEND*SCL
**************************************************

      ISTATE = 1
**** if CRE only or LTE w/o time, no time dependence -- no integration is required
      IF ( 
     *      ((NCROSS.EQ.2.OR.NCROSS.EQ.4)
     *      .AND.(.NOT.LOGTDP)
     *      .AND.(.NOT.LASWASON)  ! laser was NOT turned on
     *      .AND.NDDEP.LE.1
     *      .AND.(NEXCL.NE.0.OR.ADEN.LT.1.D-2*EDEN)
     *      .AND.IABS(NOPAC).EQ.0) ! this for electrons due to ionization

     *      .OR.NCROSS.EQ.6 .OR. NCROSS.EQ.7 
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

      CALL DIFGEAR(T,TEND,NDIM1,POP,TOLSI,FCT,NWORK,LIW,ISTATE,K,IW16)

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

        PRINT '('' At exit from S/R DVODE ISTATE='',I3)',ISTATE
        PRINT '(A,I6)','IWORK(16) =',IW16
        PRINT '(''  ***  Continue? (Y/N):'',$)'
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
          
          IF (NCROSS.NE.7) THEN
            CALL DO_TIME('Calling STEADY at',0)
            CALL STEADY(NDIM1,POPST,NMINPOP)
          ELSE
            POPST = 1.D0/NDIM1
          ENDIF
          
          CALL DO_TIME('Calling LTE at',0)
          CALL LTE(POPLTE,POP)
        ENDIF

*** Return with CRE or LTE pops as initial composition

       IF (((NCROSS.GE.2).AND.K.EQ.1).OR.NCROSS.EQ.6) THEN
         IF (NCROSS.EQ.2.OR.NCROSS.EQ.4.OR.NCROSS.EQ.6) THEN
           POP = POPST
         ELSE IF (NCROSS.EQ.3. OR. NCROSS.EQ.7) THEN
           DO K116 = 1,NDIM1
             POP(K116) = POPLTE(NM1(K116),NM2(K116))
           ENDDO
         ENDIF
         IF (IRUN.NE.1) GOTO 99
       ELSE IF (NCROSS.LT.0) THEN
         NCROSS = -NCROSS
         IF (NCROSS.EQ.6) THEN 
           POP = POPST
         ELSEIF (NCROSS.EQ.7) THEN
         	DO K116 = 1,NDIM1
             POP(K116) = POPLTE(NM1(K116),NM2(K116))
           ENDDO
		 ENDIF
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

252   ALLOCATE(ROBI(NIMIN:NIMAX,NTRMS),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('ROBI',IFLAG,ERRMSG)
      ALLOCATE(ROB3B(NIMIN:NIMAX,NTRMS),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('ROB3B',IFLAG,ERRMSG)
      ALLOCATE(ROBRR(NIMIN:NIMAX,NTRMS),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('ROBRR',IFLAG,ERRMSG)
      ALLOCATE(ROBDR(NIMIN:NIMAX,NTRMS),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('ROBDR',IFLAG,ERRMSG)

      WRITE (11,20)
      WRITE (12,'(/," EFFECTIVE RATES: ",36X,
     *   " CollRec",6X,"RadRec",7X,"DielRec",6X,"   CX",11X,
     *   " CollIon ",5X,"AutoIon ",5X,"PhotIon")')

      DO KK=NSPMIN,NSPMAX
       PRMIKK=0.D00

       TOTION = 0.D0
       FRACION = 0.D0
       FRACPI  = 0.D0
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
  21  FORMAT(I5,1X,I2.2,'/',I5.5,1X,A14,1P,2(1X,E9.2),0P,2(1X,F11.4),
     * 6(1X,1PE9.2))


      DEALLOCATE(ROBI,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('ROBI',IFLAG,ERRMSG)
      DEALLOCATE(ROB3B,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('ROB3B',IFLAG,ERRMSG)
      DEALLOCATE(ROBDR,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('ROBDR',IFLAG,ERRMSG)
      DEALLOCATE(ROBRR,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('ROBRR',IFLAG,ERRMSG)


224   CONTINUE

       CALL DENTEMP(POP,NDIM1,ADEN,CHDEN,EDEN,TEV,EDCN,T,
     *             RADIUS,NEXCL,NDDEP,TEV2,PT2,PT2A,-1)

********************************************************************
***** PRINTOUT INTO FILE "total.dat" ****************
      IF (LOGIPR) GOTO 101

      DO I = 1, NDIM1

        I1  = NM1(I)
        I2  = NM2(I)
        IPP = I2
       
        IF (I2.GT.NTRM(I1)) IPP = I2 - NTRM(I1) + NNTRMS
        IF (IPR.NE.1.AND.IPR.NE.5.AND.(IPR.NE.6.OR.K.NE.NDT).
     *               AND.ITPR(I1,IPP).LT.2.AND.IPR.NE.7) CYCLE
        IDR = 0
        IF (I2.EQ.NTRM(I1)) IDR=1

        POPTI=POPT(I1)
        IF (DABS(POPT(I1)).LT.1.D-300) POPTI=1
        
        AMIN = 0.D0
        DO IV = 1,NDIM1
          AMIN = AMIN + AMAT(I,IV)*POP(IV)
        ENDDO

        AMIN = AMIN - AMAT(I,I)*POP(I)
        
751     FORMAT(A17,I2.2,'/',I5.5,A4,F9.3,A1)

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
     *    ELEVLO(I),COLEAV(I),TOTRAD(I),DEGMOD(I1,I2)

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
         WRITE (11,'(I5,1X," ",I2.2,"/",I5.5,1X,A14,'' Exc:'',
     *    1PE11.4,2X,''PhE:'',1PE11.4,19x,''@  Dxc:'',1PE11.4,''  Rad:'',1PE11.4,
     *    ''  Tau:'',1PE11.4, '' Wvl:'',1PE13.6)') 
     *    J,J1,J2,QNMB(J1,J2),PROBEX(I1,I2,J2)*POPJ,PROBPEX(I1,I2,J2)*POPJ,
     *    PROBEX(I1,J2,I2)*POPI,PRAD(I1,NIDX(NTRMS,I2,J2))*POPI,TAUTMP,
     *    ((ENRG(I1,I2)-ENRG(I1,J2))*8.06554D0)**(-1)*1D5
       ELSE
         IF (ALLOCATED(TAUNUL)) TAUTMP = TAUNUL(I1,NIDX(NTRMS,J2,I2))
         IF (IPR.NE.7)
     *    WRITE (11,'(I5,1X," ",I2.2,"/",I5.5,1X,A14,'' Dxc:'',
     *    1PE11.4,''  Rad:'',1PE11.4,''  Tau:'',1PE11.4,
     *    2x,''@  Exc:'',1PE11.4)') 
     *    J,J1,J2,QNMB(J1,J2),PROBEX(I1,I2,J2)*POPJ,
     *    PRAD(I1,NIDX(NTRMS,J2,I2))*POPJ,TAUTMP,PROBEX(I1,J2,I2)*POPI
       ENDIF
       GOTO 179

c---  into smaller Z

171    IF (J1+1.EQ.I1) THEN
       IF (J2.EQ.NTRM(J1).AND.I2.EQ.1) THEN
         IF (IPR.NE.7)
     *    WRITE (11,'(I5,1X," ",I2.2,"/",I5.5, 1X,A14,'' Ion:'',
     *    1PE11.4,''  PhI:'',1PE11.4,19x
     *    ''@  RaR:'',1PE11.4,''  3bR:'',1PE11.4,
     *    ''  Xtr:'',1PE11.4,
     *    ''  DiR:'',1PE11.4)') J,J1,J2,QNMB(J1,J2),PROBI(J1,I2,J2)*POPJ,
     *    PROBPI(J1,I2,J2)*POPJ,
     *    PROBRR(J1,I2,J2)*POPI,PROB3B(J1,I2,J2)*POPI,EXTRA(J1,J2)*POPI,
     *    PROBDR(J1,1)*POPI
       ELSE IF(J2.GT.NTRM(J1)) THEN
         IF (DABS(PROBAI(J1,I2,J2-NTRM(J1))) .GT. 1.D-300) THEN
         IF (IPR.NE.7)
     *      WRITE (11,'(I5,1X," ",I2.2,"/",I5.5,1X,A14,'' Aut:'',
     *      1PE11.4,36x,
     *      ''@  DiR:'',1PE11.4)') 
     *      J,J1,J2,QNMB(J1,J2),PROBAI(J1,I2,J2-NTRM(J1))*POPJ,
     *      PROBDC(J1,I2,J2-NTRM(J1))*POPI
         ELSE IF (DABS(PROBI(J1,I2,J2)) .GT. 1.D-300) THEN
         IF (IPR.NE.7)
     *    WRITE (11,'(I5,1X," ",I2.2,"/",I5.5,1X,A14,'' Ion:'',
     *    1PE11.4,''  PhI:'',1PE11.4,19x
     *    ''@  RaR:'',
     *    1PE11.4,''  3bR:'',1PE11.4,''  Xtr:'',1PE11.4)') 
     *    J,J1,J2,QNMB(J1,J2),PROBI(J1,I2,J2)*POPJ,PROBPI(J1,I2,J2)*POPJ,
     *    PROBRR(J1,I2,J2)*POPI,PROB3B(J1,I2,J2)*POPI,
     *    EXTRA(J1,J2)*POPI
         END IF
       ELSE IF(I2.EQ.1) THEN
         IF (IPR.NE.7)
     *    WRITE (11,'(I5,1X," ",I2.2,"/",I5.5,1X,A14,'' Ion:'',
     *    1PE11.4,''  PhI:'',1PE11.4,19x
     *    ''@  RaR:'',
     *    1PE11.4,''  3bR:'',1PE11.4,''  Xtr:'',1PE11.4)') 
     *    J,J1,J2,QNMB(J1,J2),PROBI(J1,I2,J2)*POPJ,PROBPI(J1,I2,J2)*POPJ,
     *    PROBRR(J1,I2,J2)*POPI,PROB3B(J1,I2,J2)*POPI,
     *    EXTRA(J1,J2)*POPI
       ELSE 
         IF (IPR.NE.7)
     *    WRITE (11,'(I5,1X," ",I2.2,"/",I5.5,1X,A14,'' Ion:'',
     *    1PE11.4,''  PhI:'',1PE11.4,19x
     *    ''@  RaR:'',1PE11.4,''  3bR:'',1PE11.4)') 
     *    J,J1,J2,QNMB(J1,J2),PROBI(J1,I2,J2)*POPJ,PROBPI(J1,I2,J2)*POPJ,
     *    PROBRR(J1,I2,J2)*POPI,PROB3B(J1,I2,J2)*POPI
       ENDIF
      ELSE 
       IF (I2.EQ.1) THEN
        IF (J1.EQ.I1-2) THEN
           WRITE (11,'(I5,1X," ",I2.2,"/",I5.5,1X,A14,'' DIn:'',
     *      1PE11.4,36x,''@'')') J,J1,J2,QNMB(J1,J2),
     *      0.
        ELSE IF(J1+2.LT.I1.AND.J2.EQ.1) THEN
           WRITE (11,'(I5,1X," ",I2.2,"/",I5.5,1X,A14,'' MIn:'',
     *      1PE11.4,36x,''@'')') J,J1,J2,QNMB(J1,J2),0.
        ENDIF
       ENDIF
      ENDIF
        GOTO 179


c---  into higher Z

173   IF (J1-1.EQ.I1) THEN
       IF (J2.EQ.1) THEN
          IF (I2.EQ.NTRM(I1)) THEN
         IF (IPR.NE.7)
     *      WRITE (11,'(I5,1X," ",I2.2,"/",I5.5,1X,A14,'' RaR:'',
     *      1PE11.4,''  3bR:'',1PE11.4,''  DiR:'',1PE11.4,''  @  Ion:'',
     *      1PE11.4,''  PhI:'',1PE11.4)') J,J1,J2,QNMB(J1,J2),PROBRR(I1,J2,I2)*POPJ,
     *      PROB3B(I1,J2,I2)*POPJ,PROBDR(I1,1)*POPJ,
     *      PROBI(I1,J2,I2)*POPI,PROBPI(I1,J2,I2)*POPI
          ELSE IF(I2.GT.NTRM(I1)) THEN
         IF (IPR.NE.7)
     *      WRITE (11,'(I5,1X," ",I2.2,"/",I5.5,1X,A14,'' RaR:'',
     *      1PE11.4,''  3bR:'',1PE11.4,''  Dic:'',1PE11.4,2x,''@  Ion:'',
     *      1PE11.4,''  PhI:'',1PE11.4,''  Aut:'',1PE11.4)') J,J1,J2,QNMB(J1,J2),
     *      PROBRR(I1,J2,I2)*POPJ,PROB3B(I1,J2,I2)*POPJ,
     *      PROBDC(I1,J2,I2-NTRM(I1))*POPJ,PROBI(I1,J2,I2)*POPI,PROBPI(I1,J2,I2)*POPI,
     *      PROBAI(I1,J2,I2-NTRM(I1))*POPI
          ELSE
         IF (IPR.NE.7)
     *      WRITE (11,'(I5,1X," ",I2.2,"/",I5.5,1X,A14,'' RaR:'',
     *      1PE11.4,''  3bR:'',1PE11.4,''  Xtr:'',1PE11.4,
     *      2x,''@  Ion:'',1PE11.4,''  PhI:'',1PE11.4)') 
     *      J,J1,J2,QNMB(J1,J2),PROBRR(I1,J2,I2)*POPJ,
     *      PROB3B(I1,J2,I2)*POPJ,EXTRA(I1,I2)*POPJ,
     *      PROBI(I1,J2,I2)*POPI,PROBPI(I1,J2,I2)*POPI
          ENDIF
       ELSE IF(I2.GT.NTRM(I1)) THEN
         IF (IPR.NE.7)
     *    WRITE (11,'(I5,1X," ",I2.2,"/",I5.5,1X,A14,'' RaR:'',
     *    1PE11.4,''  3bR:'',1PE11.4,''  Dic:'',1PE11.4,2x,''@  Ion:'',
     *    1PE11.4,''  PhI:'',1PE11.4,''  Aut:'',1PE11.4)') J,J1,J2,QNMB(J1,J2),
     *    PROBRR(I1,J2,I2)*POPJ,PROB3B(I1,J2,I2)*POPJ,
     *    PROBDC(I1,J2,I2-NTRM(I1))*POPJ,PROBI(I1,J2,I2)*POPI,PROBPI(I1,J2,I2)*POPI,
     *    PROBAI(I1,J2,I2-NTRM(I1))*POPI
       ELSE 
         IF (IPR.NE.7)
     *   WRITE (11,'(I5,1X," ",I2.2,"/",I5.5,1X,A14,'' RaR:'',
     *   1PE11.4,''  3bR:'',1PE11.4,''  Xtr:'',1PE11.4,2x,
     *   ''@  Ion:'',1PE11.4,''  PhI:'',1PE11.4)') J,J1,J2,
     *   QNMB(J1,J2),PROBRR(I1,J2,I2)*POPJ,
     *   PROB3B(I1,J2,I2)*POPJ,EXTRA(I1,I2)*POPJ,PROBI(I1,J2,I2)*POPI,PROBPI(I1,J2,I2)*POPI
       ENDIF
      ENDIF 



179   CONTINUE
      
       
        ENDDO
      ENDDO
 157  FORMAT(/,'    I   Z/#       Conf   State      Energy      Pop',
     * '       Pop/Ion       A         Outflux     Influx      Out/Inf',
     * '     ELoss      CollDep     TotRad     DegMod',
     * /,I5,2X,I2.2,"/",I5.5,1X,A14,2X,F10.4,10(1X,1PE11.4),/)
 160  FORMAT (I4,1X,F9.4,1X,I3,1X,F9.4,1P,5(1x,E10.3))

101   CONTINUE

*** deallocate some arrays

      DEALLOCATE(PROBDC,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('PROBDC',IFLAG,ERRMSG)
      DEALLOCATE(PROBAI,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('PROBAI',IFLAG,ERRMSG)
      DEALLOCATE(COLEAV,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('COLEAV',IFLAG,ERRMSG)
      DEALLOCATE(TOTRAD,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('TOTRAD',IFLAG,ERRMSG)

      IF (NCROSS.EQ.5) STOP ' done with NCROSS=5'


*****************************************************************
*** Spectrum at every NSPECTth step ***

      IF(NSPECT.GE.1) THEN
        IF ( K.EQ.NDT  .OR. 
     *    NSPECT.EQ.99 .OR. NSPECT.EQ.98 .OR.
     *   (NSPECT.GE.2 .AND. K.EQ.(K/NSPECT)*NSPECT)
     *   ) THEN
          IF (NOSPCT.GT.0) THEN
            WRITE (FNAME1,114) TEND,'.spc'
            WRITE (FNAME2,114) TEND,'.spe'
            WRITE (FNAME3,114) TEND,'.abc'
            PRINT *
            PRINT *,' ++++++ Making spectrum file ',FNAME1,'...'
            PRINT *
            OPEN (16,FILE=FNAME1)
            OPEN (17,FILE=FNAME2)
            OPEN (18,FILE=FNAME3)
          ENDIF
          CALL SATSP(0,'',ISPCTR,ITOTLN)
          IF (NOSPCT.GT.0) THEN 
            CLOSE (16)
            CLOSE (17)
            CLOSE (18)
          END IF
        ENDIF
      ENDIF
      
114   FORMAT (1PE14.8,a4)

*** Continuum at every IFBSPR-th step ***
c      print*,' --- IFBSPR ',IFBSPR
      IF (IFBSPR.GE.1) THEN 
        IF (
     *   (IFBSPR.EQ.99 .OR. K.EQ.NDT .OR.
     *   (IFBSPR.GE.2.AND.K.EQ.(K/IFBSPR)*IFBSPR))
     *  ) THEN
      
          WRITE (FNAME2,114) TEND,'.fbs' 
          WRITE (FNAME3,114) TEND,'.fba' 
          OPEN (27,FILE=FNAME2)
          OPEN (28,FILE=FNAME3)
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
  
          DO KFBC = NSPMIN,NSPMAX-1
            DO KFBC1 = 1,NTOTRM(KFBC)
              DO KFB1 = 0,IFBPNT
                FBABSP(KFB1) = FBABSP(KFB1) + FBABZ(NMT(KFBC,KFBC1),KFB1) * 
     *                       EFFION1 * POP(NMT(KFBC,KFBC1))
              ENDDO
            ENDDO
          ENDDO
  
          DO KFB1 = 0,IFBPNT
            FBENRG = FBELOW + DFBENR*KFB1
            FFABS = 32.D0/3.D0*DSQRT(PI/3.D0)*1.2041D-38*DSQRT(RY/TEV)*   
     *        Z2MEAN*EFFION1*EDEN*(1-DEXP(-FBENRG/TEV))/(FBENRG)**3.D0 !in cm-1 2 is averaged Biberman factor (very approximate) 
            WRITE (27,'(3(5X,E15.8E3))') FBENRG,FBSPCT(KFB1),
     *       32.D0/3.D0*DSQRT(PI/3.D0)*7.94D-26*2.998D10*DSQRT(RY/TEV)*
     *       Z2MEAN*EFFION1*EDEN*DEXP(-FBENRG/TEV)*1.602D-19      ! J/s/cm3/eV, 2 is averaged Biberman factor (very approximate)
            WRITE (28,'(3(5X,E15.8E3))') FBENRG,FBABSP(KFB1),FFABS
          ENDDO
          
  
c        FFABS = 32.D0/3.D0*DSQRT(PI/3.D0)*7.94D-26*2.998D10*6.582D-16*DSQRT(RY/TEV)*    !Multiply by h J/cm3
c     *     Z2MEAN*EFFION1*EDEN*(1-DEXP(-FBENRG/TEV))*1.602D-19 * 2.D0  
c        FFABS =FFABS*4.7974D10/(FBENRG)**3.D0 !in cm-1 c^2/2h/nu^3
  
          CLOSE (27,STATUS='KEEP')
          CLOSE (28,STATUS='KEEP')
      
        ENDIF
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
c      WRITE (18,'(1pE14.7,$)') TEND
      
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
c          WRITE (18,'(2x,1pE14.6E3,$)') POP(NMT(L1,L2))*ADEN2Z

          WRITE (NFILE,317) TEND,POP(NMT(L1,L2)),
     *     POP(NMT(L1,L2))/PSTFCT,
     *     POP(NMT(L1,L2))/POPT(L1),
     *     POP(NMT(L1,L2))*ADEN1Z/DEGN(L1,L2),
     *     POP(NMT(L1,L2))/POPT(L1)/DEGN(L1,L2),
     *     POPCE(L1,L2),POPLTE(L1,L2),POPST(NMT(L1,L2)),
     *     ELEVLO(NMT(L1,L2))

!          IF (NOPAC.NE.0) THEN
!            DO L5=1,L2-1
!              WRITE (NFILE,'(2X,1PE14.7,$)') TAUNUL(L1,NIDX(NTRMS,L2,L5))
!            ENDDO
!          ENDIF

!          WRITE (NFILE,'(1x)')

        ENDDO

        RLOSST = RLOSST + RLOSS(L1)
        ELOSST = ELOSST + ELOSS(L1)

      ENDDO

      IF (NOPAC.NE.0) THEN 
        DEALLOCATE(TAUNUL,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('TAUNUL',IFLAG,ERRMSG)
      ENDIF


c      WRITE (17,'(1x)')    
c      WRITE (18,'(1x)')    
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

      DEALLOCATE(PROBI,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('PROBI',IFLAG,ERRMSG)
      DEALLOCATE(PROB3B,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('PROB3B',IFLAG,ERRMSG)

c      IF (LASER.OR.PLANCK.GT.1.D-20) THEN
        DEALLOCATE(PROBPI,STAT=IFLAG,ERRMSG=ERRMSG)
          CALL CHDALL('PROBPI',IFLAG,ERRMSG)
c      ENDIF

c --- deallocate free-bound spectrum array
      IF (IFBSPR.GE.1) THEN 
        DEALLOCATE (FBSPCT,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('FBSPCT',IFLAG,ERRMSG)
        DEALLOCATE (FBZ,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('FBZ',IFLAG,ERRMSG)
        DEALLOCATE (FBABSP,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('FBABSP',IFLAG,ERRMSG)
        DEALLOCATE (FBABZ,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('FBABZ',IFLAG,ERRMSG)
      ENDIF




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
317   format (1pE14.7,9(2x,1pE14.6E3))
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
     *             RADIUS,NEXCL,NDDEP,TEV2,PT2,PT2A,0)

      IF(K.EQ.NDT) CLOSE(11,STATUS='KEEP')
      CLOSE (15,STATUS='KEEP')
      
      IF (ISELFN.EQ.0) THEN
c        CLOSE (17,STATUS='DELETE')
c        CLOSE (18,STATUS='DELETE')
      ELSE
c        CLOSE (17,STATUS='KEEP')
c        CLOSE (18,STATUS='KEEP')
      ENDIF

      CALL DO_TIME('Calling final LTE at',0)
      CALL LTE(POPLTE,POP)
      CALL DO_TIME('Calling final COR at',0)
      CALL COR(POPCE)

      IF (NCROSS.NE.2.AND.NCROSS.NE.6.AND.NCROSS.NE.7) THEN
          CALL DO_TIME('Calling final STEADY at',0)
          CALL STEADY(NDIM1,POPST,NMINPOP)
      ENDIF

c --- final output of ion populations

      CALL FCSD(NSPMIN,NSPMAX,POPT,TEV,EDEN)

c --- final output into ltecorst.dat ---

      OPEN (27,FILE='ltecorst.dat')
      WRITE(27,'("#   No  Z   No  ",6X,"Pop",9X,"LTE",7X,"Pop/LTE",
     *  6X,"Corona",5X,"Pop/Cor",5X," CRE  ",5X,
c     *  "CRE1/CRE",5X,
     *  " Pop/CRE",5X,"CRE/LTE",5X," Pop")')

      ALLOCATE(POPMAR(NTRMS),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('POPMAR',IFLAG,ERRMSG)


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
        
        WRITE(27,'(I5,"  ",I2.2," ",I5.5," ",9(2X,1PE10.3))')
     *    KIT,NM1(KIT),NM2(KIT),POP(KIT),POPLTE(NM1(KIT),NM2(KIT)),
     *    POP(KIT)/POPLTE(NM1(KIT),NM2(KIT)),POPCE(NM1(KIT),NM2(KIT)),
     *    POPCE1,POPST(KIT),
c     *    POPST1(KIT)/POPST(KIT),
     *    POP(KIT)/POPST(KIT),
     *    POPST(KIT)/POPLTE(NM1(KIT),NM2(KIT))
      ENDDO

      WRITE (27,'(/,"# Total:",8X,2(2X,1PE10.3),2(14X,1PE10.3))') 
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

      DEALLOCATE(POPMAR,STAT=IFLAG,ERRMSG=ERRMSG)
       CALL CHDALL('POPMAR',IFLAG,ERRMSG)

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


      RETURN

2244  STOP 'ERROR in QUASI: Write to total.dat -- maybe quota?..'     
2245  STOP 'ERROR in QUASI: reading excit.bin'     
2247  STOP 'ERROR in QUASI: reading bcfp.bin'     
2251  STOP 'ERROR in QUASI: reading rrec.bin'     
2237  STOP 'ERROR in QUASI: reading ms.inp'     
1011  STOP 'ERROR when opening ltecorst1.dat'     
      END


******************************************************************


      SUBROUTINE DIFGEAR(T,TEND,NDIM1,POP,TOLSI,FCT,
     *   NWORK,LIW,ISTATE,K,IW16)

******************************************************************
****    Call to NAG subroutine D02EAF
**** output: POP
******************************************************************

      IMPLICIT REAL*8 (A-H,O-Z)
      INCLUDE 'param.inc'

      EXTERNAL FCT,FCTSRC,PEDERV
      DIMENSION POP(NDIM1),IPAR(NDIM1)
      COMMON /SOURCE/ SRCAMP,TIMEND,ISOURC,ISRCLV
      COMMON /INTEGR/ AMAT(NDIM,NDIM)
      COMMON /SCALE/ DSCL,SCL      
      CHARACTER RELABS*1,ERRMSG*100
      
      ALLOCATABLE IWORK(:),WORKEAF(:),ATMP(:,:)

      ALLOCATE (IWORK(LIW+1000),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('IWORK',IFLAG,ERRMSG)
      ALLOCATE (WORKEAF(NWORK),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('WORKEAF',IFLAG,ERRMSG)
      ALLOCATE (ATMP(NDIM1,NDIM1),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('ATMP',IFLAG,ERRMSG)

      IPAR = 0

      DO K1 = 1, NDIM1
        DO K2 = 1, NDIM1
          ATMP(K1,K2) = AMAT(K1,K2)
        END DO
      END DO


      IWORK = 0

      IWORK(6)  = 10000
      ITOL      = 1

c      IF (K.EQ.1) THEN
        ATOL    = 1.0D-15 ! who cares about too small populations?...
c      ELSE
c        ATOL    = 0.D0
c      ENDIF

      IOPT      = 1
      MF        = 21
      ISTATE    = 1
      ITASK     = 1
      
      WORKEAF = 0.D0

c      print*,'------ ------',T,TEND

c     not overshooting TEND
c      ITASK      = 4
c      WORKEAF(1) = TEND*1.001D0

c     define the step size (1/10th of TEND-T)

       WORKEAF(5) = (TEND - T)/1.D6
c      print*,' ini step to use: ',WORKEAF(5)
c      WORKEAF(5) = 0.D0

      DT = TEND - T

      IF (ISOURC.EQ.0) THEN
      	CALL DVODE(FCT,NDIM1,POP,T,TEND,ITOL,TOLSI,ATOL,ITASK,ISTATE,
     *           IOPT,WORKEAF,NWORK,IWORK,LIW,PEDERV,MF,ATMP,IPAR)
      ELSE
      	CALL DVODE(FCTSRC,NDIM1,POP,T,TEND,ITOL,TOLSI,ATOL,ITASK,ISTATE,
     *           IOPT,WORKEAF,NWORK,IWORK,LIW,PEDERV,MF,ATMP,IPAR)
      ENDIF
     
      IW16 = IWORK(16)
      WRITE (*,'("  ####   Integration: ",1PE10.3,A,I4,A,1PE10.3,A,/)') 
     *  DT*DSCL,' s done by ',IWORK(11),
     *   ' steps of ',WORKEAF(11)*DSCL,' s'

      DEALLOCATE (WORKEAF,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('WORKEAF',IFLAG,ERRMSG)
      DEALLOCATE (IWORK,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('IWORK',IFLAG,ERRMSG)
      DEALLOCATE (ATMP,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('ATMP',IFLAG,ERRMSG)

      RETURN
      END


******************************************************************

       SUBROUTINE LTE(POPLTE,POP)

cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here calculated are the level populations in
****    Local Thermodynamical Equilibrium for Tev and Eden given
**** output: POPLTE
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc


      IMPLICIT REAL*8 (A-H,O-Z)

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0

      DIMENSION POPLTE(NIMIN:NIMAX,NTRMS),STS(NIMIN:NIMAX),POP(NDIM)
     * ,NTRM(NIMIN:NIMAX),CIBM(NIMIN:NIMAX,NTRMS),COEF(NIMIN:NIMAX),
     * NTRM0(NIMIN:NIMAX),NATRM0(NIMIN:NIMAX)
     * , ENRG(NIMIN:NIMAX,NTRMS),DEGN(NIMIN:NIMAX,NTRMS),
     * ENRG1(NIMIN:NIMAX,NTRMS)
     * ,POPT(NIMIN:NIMAX),NI(NIMIN:NIMAX,NTRMS),NATRM(NIMIN:NIMAX),
     * NTOTRM(NIMIN:NIMAX)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS)
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NATRM0,NTOTRM
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS

      RW   = 6.043D21*TEV32/EDEN
      STS  = 0.D0
      COEF = 0.D0
      POPT = 0.D0

      DO K=NSPMIN,NSPMAX
        DO K1=1,NTOTRM(K)
          COEF(K) = COEF(K)+ENRG1(K,K1)*DEGN(K,K1)*DEXP(-ENRG(K,K1)/TEV)
          STS(K)  = STS(K)+DEGN(K,K1)*DEXP(-ENRG(K,K1)/TEV)
c      write (*,*) 'Z',K,'State', K1,'sw',DEGN(K,K1) 
        ENDDO
      ENDDO
      POPT(NSPMIN)=1.D0

      DO K1=NSPMIN+1,NSPMAX
       POPT(K1)=POPT(K1-1)*STS(K1)/STS(K1-1)*RW*DEXP(-ENRG1(K1-1,1)/TEV)
      ENDDO

      IF (NSPMAX.EQ.NUCCH+1) POPLTE(NUCCH+1,1)=POPT(NUCCH+1)

      DO K = NSPMIN,NSPMAX
        IF(K.EQ.NUCCH+1) EXIT
        CF=0.D0
        POPLTE(K,1) = 1.D0

        DO K1 = 1,NTOTRM(K)
          POPLTE(K,K1) = POPLTE(K,1)*DEGN(K,K1)/DEGN(K,1)
          POPLTE(K,K1) = POPLTE(K,K1)*DEXP(-ENRG(K,K1)/TEV)
          CF = CF + POPLTE(K,K1)
        ENDDO

        DO K2 = 1,NTOTRM(K)
          POPLTE(K,K2) = POPLTE(K,K2)/CF*POPT(K)
        ENDDO
      ENDDO

      TOT=0.D0

      DO L=NSPMIN,NSPMAX
        DO L1=1,NTOTRM(L)
          TOT = TOT + POPLTE(L,L1)
        ENDDO
      ENDDO

      POPLTE = POPLTE/TOT

c --- b coefficient
      OPEN (27,FILE='bcoeff.dat')
      DO M = NSPMIN,NSPMAX-1
        DO M1 = 1,NTOTRM(M)
          WRITE (27,'(E12.5,2x,E12.5)') 
     *      1.D0-ENRG1(M,M1)/ENRG1(M,1),
     *         POP(NMT(M,M1))/DEGN(M,M1)
     *        *DEGN(M+1,1)/POP(NMT(M+1,1))
     *        *RW*DEXP(-ENRG1(M,M1)/TEV)
        ENDDO
        WRITE (27,*)
      ENDDO
      CLOSE (27)
      
      RETURN
      END

******   FOR DELTA INITIAL ONLY **************************

      SUBROUTINE COR(POPCE)

cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here calculated are the level populations in
****    Coronal Equilibrium for Tev and Eden given
**** output: POPCE
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0

c      REAL*4 PROBRR,PROBEX,PRAD,PROBDR,PICOR

      DIMENSION PROBEX(NIMIN:NIMAX,NTRMS,NTRMS),
     * PRAD(NIMIN:NIMAX,NTRMS*(NTRMS-1)/2),PROBPEX(NIMIN:NIMAX,NTRMS,NTRMS)
     *  ,PICOR(NIMIN:NIMAX),PROBRR(NIMIN:NIMAX,NTRMS,NTRMS),
     * PROBDR(NIMIN:NIMAX,1)
     *  ,NI(NIMIN:NIMAX,NTRMS),
     * NATRM(NIMIN:NIMAX)
      DIMENSION POPCE(NIMIN:NIMAX,NTRMS),RRI(NIMIN:NIMAX,NIMIN:NIMAX),
     * NTOTRM(NIMIN:NIMAX)
      DIMENSION NTRM(NIMIN:NIMAX),CIBM(NIMIN:NIMAX,NTRMS),
     * R(NIMIN:NIMAX,NTRMS)
      DIMENSION ENRG(NIMIN:NIMAX,NTRMS),DEGN(NIMIN:NIMAX,NTRMS),
     * ENRG1(NIMIN:NIMAX,NTRMS)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS),
     * NTRM0(NIMIN:NIMAX),NATRM0(NIMIN:NIMAX)
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /NZ/NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NATRM0,NTOTRM
      COMMON/R/ ENRG1,ENRG,DEGN,CIBM
      COMMON/PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /CE/PRAD,PICOR,PROBEX,PROBPEX,PROBRR,PROBDR
      COMMON /DMNSN/NDIM1

      POPCE=0.D0
      PRA=0.D0

      DO K = NSPMIN,NSPMAX-1
        PRR=0.D0

        DO K1 = 2,NTOTRM(K)
          
          PTOT=0.D0

          DO K2 = 1,K1-1
            PTOT=PTOT + PRAD(K,NIDX(NTRMS,K1,K2)) + PROBEX(K,K2,K1) ! <-- not real CORONA
          ENDDO                                         ! because of DEEXC

          DO K11 = 1,NTOTRM(K+1)
            PRR=PRR+PROBRR(K,K11,K1)
          ENDDO

          IF (PTOT.EQ.0.D0) THEN
            PRINT *,'> > > CORONA Warning: PTOT = 0 for ZI=',
     *        K,', Level ',K1,' ==>> CORONA failed'
            RETURN
          ENDIF
          R(K,K1)=PROBEX(K,K1,1)/PTOT

        ENDDO

**** PICOR: prob of ion from ground to ground

        RRI(K+1,K)=PICOR(K)/(PRR+PROBRR(K,1,1)+PROBDR(K,1))
      ENDDO

      POPCE(NSPMIN,1)=1.D0

      DO K = NSPMIN,NSPMAX-1
        POPCE(K+1,1) = POPCE(K,1)*RRI(K+1,K)
        DO K1 = 2,NTOTRM(K)
          POPCE(K,K1) = POPCE(K,1)*R(K,K1)
        ENDDO
      ENDDO

      TOT=0.D0

      DO L = NSPMIN,NSPMAX
        DO L1 = 1,NTOTRM(L)
          TOT = TOT + POPCE(L,L1)
        ENDDO
      ENDDO

      IF(TOT.EQ.0.D0) PRINT '('' TOT in COR = 0!'')'

15    POPCE=POPCE/TOT

      RETURN
      END


*******************************************************************

      SUBROUTINE STEADY(NDIM1,POPST,NN)

cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here calculated are the level populations in          ****
****    Collisional-Radiative Equilibrium                     ****
****    for Tev and Eden given                                ****
**** output: POPST
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)

c      EXTERNAL F04ATF

      INCLUDE 'param.inc'

      DIMENSION POPST(NDIM1)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS)
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /INTEGR/ AMAT(NDIM,NDIM)
      COMMON /TOLER/ TOLII,TOLSI,TOLSM
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      
      CHARACTER ERRMSG*100

      ALLOCATABLE ST(:,:),IPIV(:),POPST1(:)


      IF (IREC.EQ.15) THEN  ! just this for time-dependent with no excitation
        POPST = 1.D0/NDIM1  ! to avoid zero-matelem for steady
        RETURN
      END IF

      
      
      ALLOCATE (ST(NDIM1-1,NDIM1-1),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('ST',IFLAG,ERRMSG)
      ALLOCATE (IPIV(NDIM1-1),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('IPIV',IFLAG,ERRMSG)
      ALLOCATE (POPST1(NDIM1-1),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('POPST1',IFLAG,ERRMSG)
      

c      PRINT '(/,A,I3,"/",I5.5,/)', ' --- --- Level for diagonalization: ',NM1(NN),NM2(NN)

      IKK=0
10    IKK=IKK+1

      ST     = 0.D0
      POPST  = 0.D0
      POPST1 = 0.D0
c      ST1    = 0.D0
      
      COEFF = 1.D00 ! the final result should NOT depend on COEFF
      COEFF = -1.D0/AMAT(NN,NN) ! the final result should NOT depend on COEFF

      DO K = 1,NN-1
        POPST1(K) = -AMAT(K,NN)*COEFF
        DO K1 = 1,NN-1
          ST(K,K1) = AMAT(K,K1)
        ENDDO
        DO K1=NN+1,NDIM1
          ST(K,K1-1)= AMAT(K,K1)
        ENDDO
      ENDDO

      DO K=NN+1,NDIM1
        POPST1(K-1)= -AMAT(K,NN)*COEFF
        DO K1 = 1,NN-1
          ST(K-1,K1) = AMAT(K,K1)
        ENDDO
        DO K1=NN+1,NDIM1
          ST(K-1,K1-1)= AMAT(K,K1)
        ENDDO
      ENDDO

******************
      IFAIL=1

c----
       CALL DGESV(NDIM1-1,1,ST,NDIM1-1,IPIV,POPST1,NDIM1-1,IFAIL)
c       CALL DGEFS(ST,NDIM1-1,NDIM1-1,POPST1,1,IND,WORK,IWORK)   ! consistently give seg fault

       DO KS = 1,NDIM1-1
         POPST(KS) = POPST1(KS)
       ENDDO
c----

      DEALLOCATE (ST,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('ST',IFLAG,ERRMSG)
      DEALLOCATE (IPIV,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('IPIV',IFLAG,ERRMSG)

      IF (IFAIL.NE.0) THEN
        PRINT '(A,I5)',' DGESV: IFAIL =',IFAIL
         IF (IFAIL.EQ.1) THEN
          IF (IKK.NE.1) THEN
            NN = NN - 1
          ELSE
            NN = NDIM1/2 + 1
          ENDIF
          IF (NN.EQ.2) GOTO 20
            WRITE (6,'(A,i2,A)') 'Attempt No. ',IKK,' for STEADY failed...redoing.'
            WRITE (12,'(A,i2,A)') 'Attempt No. ',IKK,' for STEADY failed...redoing.'
          GOTO 10  
        ENDIF 
20      PRINT'(''STEADY: On exit from DGESV IFAIL ='',i8,4h !!!)',IFAIL
      ELSE
c        PRINT '(''  Successful  STEADY index: '',i5)',NN
      ENDIF

      TOT = COEFF

      DO L = 1,NDIM1-1
        TOT = TOT + POPST1(L)
      ENDDO

      IF(TOT.LE.0.D0) PRINT '('' ****** TOT(STEADY)='',1pd9.2)',TOT

      DO L = 1,NN-1
        POPST(L) = POPST1(L)/TOT
      ENDDO
      DO L = NDIM1,NN+1,-1
        POPST(L) = POPST1(L-1)/TOT
      ENDDO

      POPST(NN) = COEFF/TOT

      DEALLOCATE (POPST1,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('POPST1',IFLAG,ERRMSG)

c      do k1=1,ndim1
c        print*,popst(k1)
c      enddo

      RETURN
      END


******************************************************************


      SUBROUTINE DENTEMP(POP,NDIM1,ADEN,CHDEN,EDEN,TEV,EDCN,T,
     *                   RADIUS,NEXCL,NDDEP,TEV2,PT2,PT2A,K0)


**********************************************************
****    Here current Electron Density is calculated   ****
**** output parameters: EDEN, CHDEN, ZMEAN            ****
**********************************************************


      IMPLICIT REAL*8 (A-H,O-Z)

      INCLUDE 'param.inc'

      DIMENSION POP(NDIM1)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS)
      COMMON /DMTRM/ NM1,NM2,NMT
      COMMON /ZMEAN/ ZMEAN,Z2MEAN,Z2ION,ELOSST,RLOSST,RRLOST
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      
      IF (NDIM.LT.NDIM1) STOP 'ERROR in DENTEMP: NDIM << NDIM1!'

      TOT    = 0.D0
      TOTCH  = 0.D0
      ZMEAN  = 0.D0
      Z2MEAN = 0.D0
      Z2ION  = 0.D0
      STDEV  = 0.D0
      SKEW   = 0.D0

      DO LY=1,NDIM1
        IF (NM1(LY).GT.1) TOTCH = TOTCH + POP(LY)
        ZMEAN = ZMEAN + (NM1(LY)-1)*POP(LY)
        Z2MEAN = Z2MEAN + (NM1(LY)-1)*(NM1(LY)-1)*POP(LY)
        TOT   = TOT   + POP(LY)
      ENDDO
      
      DO LY1 = 1,NDIM1
        STDEV = STDEV + (NM1(LY1) - 1 - ZMEAN)**2*POP(LY1)
        SKEW = SKEW + (NM1(LY1) - 1 - ZMEAN)**3*POP(LY1)
      ENDDO

      ADEN  = ADEN*TOT
      CHDEN = ADEN*TOTCH/TOT
      ZMEAN = ZMEAN/TOT
      Z2ION = Z2MEAN*ADEN/TOT
      STDEV = DSQRT(STDEV)/TOT
      SKEW  = SKEW/TOT
      
      EDEN = 0.D0

****  the following division by TOT is important for calculations
****  with source
      IF (NEXCL .EQ. 0) THEN
        DO K1=1,NDIM1
          EDEN = EDEN + ADEN*POP(K1)*(NM1(K1)-1)/TOT
        ENDDO
      ENDIF

      EDEN = EDEN + EDCN

**** multicomponent start

c      IF (NDEBUG.EQ.3) THEN 
c        OPEN (25,FILE='edcn.tmp')
c        WRITE (25,*) EDEN
c        CLOSE (25, STATUS='KEEP')

c        CALL MYSTOP

c        OPEN (25,FILE='mccrm.edn')
c        READ (25,*) EDCN1
c        CLOSE (25)

c        EDEN = EDCN1

c      ENDIF
**** multicomponent end     

      IF (NDDEP.EQ.3.OR.NDDEP.EQ.5) THEN
        IF (BP.NE.0.D0) THEN      
          EDEN = EDEN + DABS(BP)
          BP1  = DABS(BP)/EDEN
        ELSE IF (PT2.NE.0.D0) THEN
          EDEN = EDEN + DABS(PT2)
          PT2 = DABS(PT2)/EDEN
        ENDIF
      ELSE IF (PT2A.LT.0.D0) THEN
        PT2 = DABS(PT2A)/ZMEAN
      ELSE
        BP1  = DABS(BP)
      ENDIF
      
      IF (EDEN .LE. 0.D0) THEN
        PRINT *,'EDEN = ',EDEN
        STOP 'ERROR in QUASI: Negative EDEN: '

      ENDIF

****   printout of either second Maxwellian or beam
      IF (PT2 .GT. 0.D0) THEN
        C2 = TEV2
        W2 = 0.D0
        P2 = PT2
      ELSE
        C2 = BC
        W2 = BFW
        P2 = BP1
      ENDIF

      PRINT     9754, T,TEV,ADEN,EDEN,RADIUS
      IF(K0.LT.0) RETURN
      WRITE (15,9755) 
     *  T,TEV,ADEN,EDEN,ZMEAN,STDEV,SKEW,RADIUS,RLOSST,ELOSST,RRLOST,C2,W2,P2
      WRITE (11,'(A)') '******************************************'
      WRITE (11,9754) T,TEV,ADEN,EDEN,RADIUS
 9754 FORMAT(/,' Time =',1PE14.7,':TeV =',0PF9.2,':IDen =',1PE12.5,
     *  ':EDen =',1PE20.13,':R =',0PF9.6,/)
 9755 FORMAT(1PE15.8,2X,0PF9.2,2(2X,1PE11.4),2X,0PF6.3,3X,0PF6.3,3X,0PF6.3,1X,
     *  7(3X, 1PE10.3))

      RETURN
      END

***************************************************************

      SUBROUTINE TOTDIM(NSPMIN,NSPMAX,NTRM,NATRM,NTOTRM,
     *                   NDIM1,NM1,NM2,NMT)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here biection is set between two arrays: 
****    (Spectr.symb., Level Number) <---> (Number in total list of levels)
**** output parameters: NDIM1,NM1,NM2,NMT
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      INCLUDE 'param.inc'

      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS),
     * NTRM(NIMIN:NIMAX),
     * NATRM(NIMIN:NIMAX),NTOTRM(NIMIN:NIMAX)
     
****  ndim1  is the total number of states ****
****  including aggregate states           ****

      NTOTRM = NTRM + NATRM 
      NDIM1 = 0

c      DO I = NSPMIN,NSPMAX
c        NDIM1 = NDIM1 + NTOTRM(I)
c      ENDDO

**** setting biection between states of total list ****
**** and states for corresponding ion              ****

      NMT=0
      NM1=0
      NM2=0

      DO I1 = NSPMIN,NSPMAX
        DO I2 = 1,NTOTRM(I1)
         NDIM1 = NDIM1+1
         NM1(NDIM1) = I1
         NM2(NDIM1) = I2
         NMT(I1,I2) = NDIM1
        ENDDO
      ENDDO

c      DO I=1,NDIM1
c        J=0
c        J=NSPMIN-1
c        NTR=0
c30      J=J+1
c        NTR=NTR+NTOTRM(J)
c        IF(I.GT.NTR) GOTO 30
c        NM2(I)=I-NTR+NTOTRM(J)
c        NM1(I)=J
c        NMT(NM1(I),NM2(I))=I
c      ENDDO

      RETURN
      END

************************************************************************

c      SUBROUTINE CSOUT(NAGNAG,CIAG)
c
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
c****    Calculates cross sections or rates (for Diel. Rec. only)    ****
c****    and writes them into new files                              ****
c**** output parameters: SGM -> files with data
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
c
c      IMPLICIT REAL*8(A-H,O-Z)
c      EXTERNAL VELEED
c      INTEGER ZI,IX
c      CHARACTER CDUM,QNMB*14,FNAME*12,QNMB0*14
c
c      INCLUDE 'param.inc'
c
c      DIMENSION DEGN(NIMIN:NIMAX,NTRMS),CI(NIMIN:NIMAX,NTRMS,NTRMS),
c     * UB(NIMIN:NIMAX,NTRMS)
c      DIMENSION ENRG1(NIMIN:NIMAX,NTRMS),NAGNAG(NIMIN:NIMAX),
c     * CIAG(NIMIN:NIMAX,NTRMS),EDE(20)
c      DIMENSION NI(NIMIN:NIMAX,NTRMS),NATRM(NIMIN:NIMAX),
c     * NTOTRM(NIMIN:NIMAX),DUMMY(20)
c      DIMENSION A1(NIMIN:NIMAX),B1(NIMIN:NIMAX),C1(NIMIN:NIMAX),
c     * KSI(NIMIN:NIMAX,NTRMS)
c     * ,KSIN(NIMIN:NIMAX,NTRMS),BSMP(NIMIN:NIMAX,NTRMS,NTRMS,4),
c     * NTRM(NIMIN:NIMAX),NTRM0(NIMIN:NIMAX)
c      COMMON /PI/ PION(NIMIN:NIMAX),QNMB(NIMIN:NIMAX,NTRMS)
c      COMMON /IONIZ/ BSMP,A1,B1,C1,KSI,KSIN
c      COMMON /RREC/ RR(NIMIN:NIMAX,NTRMS,NTRMS,5), 
c     *  EXTRA(NIMIN:NIMAX,NTRMS),EXTRA0(NIMIN:NIMAX,NTRMS)
c      COMMON /RRCS/ RXX(5),PH(6,0:5,5),NHYD,LHYD
c      COMMON/R/ ENRG1,UB,DEGN,CI
c      COMMON/PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
c     * ,TEV232,RADIUS
c      COMMON /EXCIT/ XCF(NIMIN:NIMAX,NTRMS,NTRMS,7)
c      COMMON /Z/COKRA,RY,PI,EI,ZI
c      COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
c      COMMON /CI/DELE,CIC,IL,IU
c      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
c      COMMON /NINP/TINI,DT,NAGGOUT,ndt,NCROSS,NDDEP,NDIREC,NMNPP,NOPAC
c     * ,NSPECT,NSPZ,NEED
c      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
c      COMMON /EXCOM/ CEXREG
c      COMMON /IX/ TC,TC32,IX
c      COMMON /EXCF/ EXCF(6),NXN
c      COMMON /NNION/ ESCAPE(NIMIN:NIMAX,NTRMS,NTRMS),
c     * NNION(NIMIN:NIMAX,NATRMS)
c      COMMON /IONCOM/ CI3BI,CI3BR
c      DIMENSION ENRG0(NIMIN:NIMAX,NTRMS),QNMB0(NIMIN:NIMAX,NTRMS),
c     * DEGN0(NIMIN:NIMAX,NTRMS)
c     * ,CI0(NIMIN:NIMAX,NTRMS,NTRMS),KSI0(NIMIN:NIMAX,NTRMS),
c     * KSIN0(NIMIN:NIMAX,NTRMS)
c     * ,BSMP0(NIMIN:NIMAX,NTRMS,NTRMS,4),XCF0(NIMIN:NIMAX,NTRMS,NTRMS,7)
c     * NI0(NIMIN:NIMAX,NTRMS)
c
c      COMMON /DATA0/ ENRG0,BSMP0,XCF0,DEGN0,CI0,KSI0,KSIN0
c     *              ,NI0,QNMB0
c
c      DATA DUMMY/ 1.,5.,10.,20.,30.,50.,70.,100.,150.,200.,300.,
c     *   400.,500.,700.,1000.,1250.,1500.,2000.,3000.,5000./
c      DATA EDE/ 1.,1.01,1.02,1.05,1.1,1.2,1.3,1.5,1.7,2.,3.,
c     *   5.,7.,10.,20.,30.,50.,100.,200.,500./
c    
c      OPEN (29,FILE='diel_rat.dat')
c10    PRINT '('' Please, select the type of cross section:'',/,
c     * '' [E]xc/[D]eexc/[I]on/[3]br/[R]rec/Die[L]r/[F]unc/[Q]uit:'',$)'
c      READ (*,'(A1)') CDUM
c
c      IF (CDUM.EQ.'Q'.OR.CDUM.EQ.'q') THEN
c        IF (CDUM.NE.'L'.AND.CDUM.NE.'l') THEN
c          CLOSE (29,STATUS='DELETE')
c        ELSE
c          CLOSE (29,STATUS='KEEP')
c        ENDIF
c        RETURN
c      ENDIF
c
c      IF(CDUM.EQ.'F'.OR.CDUM.EQ.'f') GOTO 20
c      
c      PRINT '('' Type Z(spectr):'',$)'
c      READ (*,'(i2)') ZI
c      IF(CDUM.EQ.'L'.OR.CDUM.EQ.'l') GOTO 20
c      
c      PRINT '('' Type LOWER state number:'',$)'
c      READ (*,'(i3)') IL
c      PRINT '('' Type UPPER state number:'',$)'
c      READ (*,'(i3)') IU
c        
c      DELE = DABS ( ENRG0(ZI,IU) - ENRG0(ZI,IL) )
c      CIC = CI0(ZI,IU,IL)
c      IF(IU.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) CIC = CIAG(ZI,IL)
c      CEXREG = 2.36D-13*DABS(CIC)/DELE/DELE  !VRegemorter
c
c20    SELECT CASE (CDUM)
c
c****     Excitation cross section
c       CASE ('E','e')
c
c        WRITE(FNAME,'(I2.2,2(I3.3),".exc")') ZI,IL,IU
c        OPEN(28,FILE=FNAME)
c        WRITE (28,'("# Excitation cross section for Z = ",i2,2x,
c     *      a13," --> ",a13)') ZI,QNMB0(ZI,IL),QNMB0(ZI,IU)
c        IX=0
c
c        DO KX=1,6
c          EXCF(KX)=XCF0(ZI,IU,IL,KX)
c        ENDDO
c
c        NXN=XCF0(ZI,IU,IL,7)+.01
c        IF (IU.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) NXN=0
c
c        DO KG=1,20
c          U = DELE*EDE(KG)
c          SGM = SVFX(U)/VELEED(U,0)
c          WRITE(28,'(3(3x,1PE11.4))') U,SGM,U/DELE
c        ENDDO
c
c****     Deexcitation cross section
c       CASE ('D','d')
c
c        WRITE(FNAME,'(I2.2,2(I3.3),".dxc")') ZI,IU,IL
c        OPEN(28,FILE=FNAME)
c        WRITE (28,'("# Deexcitation cross section for Z = ",i2,2x,
c     *      a13," --> ",a13)') ZI,QNMB0(ZI,IU),QNMB0(ZI,IL)
c
c        IX=1
c        DO KX=1,6
c          EXCF(KX)=XCF0(ZI,IU,IL,KX)
c        ENDDO
c        NXN=XCF0(ZI,IU,IL,7)+.01
c
c        DO KG=2,20
c          U = DELE*(EDE(KG)-1.D0)
c          SGM = SVFX(U)/VELEED(U,0)
c          WRITE(28,'(3(3x,1PE11.4))') U,SGM,U/DELE
c        ENDDO
c
c****     Photorecombination cross section
c       CASE ('R','r')
c
c        WRITE(FNAME,'(I2.2,2(I3.3),".rrc")') ZI,IU,IL
c        OPEN(28,FILE=FNAME)
c        WRITE (28,'(''# Rad. recomb. cross section for Z = '',i2,2x,
c     *      a13)') ZI,QNMB(ZI,IL)
c        DO KX = 1,5
c          RXX(KX)=RR(ZI,IU,IL,KX)
c        ENDDO
c        EI = ENRG1(ZI,IL)+ENRG0(ZI+1,IU)
c        
c        DO KG = 2,21
c          U=EI*1.D-1*(1.D0*KG-1.D0)
c          SGM=SVFRR(U)/VELEED(U,0)
c          WRITE(28,'(3(3x,1PE11.4))') U,SGM
c        ENDDO
c
c****     Ionization cross section
c       CASE ('I','i')
c
c        WRITE(FNAME,'(I2.2,2(I3.3),".ion")') ZI,IL,IU
c        OPEN(28,FILE=FNAME)
c        WRITE (28,'(''# Ionization cross section for: Z = '',i2,2x,
c     *      a13," --> "," Z = ",i2,2x,a13)') ZI,QNMB(ZI,IL),
c     *      ZI+1,QNMB(ZI+1,IU)
c        UIL=ENRG1(ZI,IL) + UB(ZI+1,IU)
c        IF (IL.GT.NTRM(ZI)) UIL=UIL-UB(ZI+1,NNION(ZI,IL-NTRM(ZI)))
c        IF (DABS(BSMP(ZI,IU,IL,2)).LT.1.D-50) THEN
c          AA=A1(ZI)
c          BB=B1(ZI)
c          CC=C1(ZI)
c        ELSE
c          AA=BSMP(ZI,IU,IL,2)
c          BB=BSMP(ZI,IU,IL,3)
c          CC=BSMP(ZI,IU,IL,4)
c        ENDIF
c        KS=KSI(ZI,IL)
c        BS=DABS(BSMP(ZI,IU,IL,1))
c        IF (BSMP(ZI,IU,IL,1).LT.0.D0) KS=KSIN(ZI,IL)
c        CI3BI = 6.51D-14/UIL/UIL*AA*KS*BS
c        CI3BR = UIL*DEGN(ZI,IL)*EDEN/DEGN(ZI+1,IU)*1.655D-22/TC32
c        IX=0
c        DO KG = 1,20
c          U=UIL*EDE(KG)
c          SGM=SVFI3B(U)/VELEED(U,0)
c          IF(KG.EQ.1) U=UIL
c          WRITE(28,'(3(3x,1PE11.4))') U,SGM,U/UIL
c        ENDDO
c
c       CASE ('3')
c
c        WRITE (FNAME,'(I2.2,2(I3.3),".3br")') ZI,IL,IU
c        OPEN  (28,FILE=FNAME)
c        WRITE (28,'("# 3-body rec. cross section for: Z = ",i2,2x,
c     *      a13," --> "," Z = ",i2,2x,a13)') ZI+1,QNMB(ZI+1,IU),
c     *      ZI,QNMB(ZI,IL)
c        UIL=ENRG1(ZI,IL) + UB(ZI+1,IU)
c        IF (IL.GT.NTRM(ZI)) UIL=UIL-UB(ZI+1,NNION(ZI,IL-NTRM(ZI)))
c        IF (BSMP(ZI,IU,IL,2).LT.1.D-50) THEN
c          AA=A1(ZI)
c          BB=B1(ZI)
c          CC=C1(ZI)
c        ELSE
c          AA=BSMP(ZI,IU,IL,2)
c          BB=BSMP(ZI,IU,IL,3)
c          CC=BSMP(ZI,IU,IL,4)
c        ENDIF
c        KS=KSI(ZI,IL)
c        BS=DABS(BSMP(ZI,IU,IL,1))
c        IF (BSMP(ZI,IU,IL,2).LT.0.D0) KS=KSIN(ZI,IL)
c        CI3BI = 6.51D-14/UIL/UIL*AA*KS*BS
c        CI3BR = UIL*DEGN(ZI,IL)*EDEN/DEGN(ZI+1,IU)*1.655D-22/TC32
c        IX=1
c          
c        DO KG=1,20
c          U=UIL*1.D1/9.D0*(1.D0*KG-1.D0)
c          SGM=SVFI3B(U)/VELEED(U,0)
c          WRITE(28,'(3(3x,1PE11.4))') U,SGM
c        ENDDO
c
c       CASE ('L','l')
c
c        WRITE(FNAME,'(I2.2,".die")') ZI
c        OPEN  (28,FILE=FNAME)
c        WRITE (28,'(''# Rate of Dielectronic recombination for: Z = '',
c     *      i2,2x," --> "," Z = ",i2,2x)') ZI+1,ZI
c        TEVIN=TEV  !<--- Saving input value of Temp
c          
c        DO KG = 1,20
c          TEV = DUMMY(KG)
c          RATEDR = DIELREC(TEV,IABS(NDIREC)+10)/EDEN
c          WRITE(28,'(2(3x,1PE11.4))') TEV,RATEDR
c        ENDDO
c          
c        TEV=TEVIN  !<--- Restoring initial value of Temp
c
c       CASE ('F','f')
c
c        OPEN  (28,FILE='elendist.dat')
c        WRITE (28,*) '#Electron energy distribution function'
c        IF (BP.LT.1D-10) THEN
c          CALL UNIDAT(1000,1d-5,DMAX1(TEV,TEV2)*10,1,28)
c        ELSE 
c          CALL UNIDAT(1000,1d-5,BLOW,1,28)
c          CALL UNIDAT(1000,BLOW,BUPP,1,28)
c          CALL UNIDAT(1000,BUPP,BUPP*10,1,28)
c        ENDIF
c          
c      END SELECT
c        
c      CLOSE (28,STATUS='KEEP')
c      GOTO 10
c      END

************************************************************************

      SUBROUTINE UNIDAT(NPOINT,XLOW,XUPP,ICHECK,IUNIT)
      IMPLICIT REAL*8(A-H,O-Z)

**** calculates electron energy distribution function for
**** printout into elendist.dat

      DELTA = (XUPP-XLOW)/NPOINT
      DO KG=1,NPOINT+1
        X = XLOW + DELTA*(KG-1)
        WRITE (IUNIT,'(E10.3,1X,E10.3)') X,VELEED(X,ICHECK)
      ENDDO
      RETURN
      END
                
************************************************************************

      FUNCTION VELEED(U,ICHECK)

cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Returns v*F(E) or F(E), where E is the electron energy      ****
****    and F(E) is the electron energy distribution                ****
**** input: U - energy
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)
      COMMON/PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     *   ,TEV232,RADIUS
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /IX/ TC,TC32,IX
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2

      VEL = 5.93D7*DSQRT(U)
      EED = 1.9028317D-8*VEL
      EED = EED*DEXP(-U/TC)/TC32

      IF (PT2.GT.1.D-10) 
     * EED=(1-PT2)*EED+PT2*1.9028317D-8*VEL*DEXP(-U/TEV2)/TEV232

      IF (BP1.GT.1.D-10) THEN
        EED=(1-BP1)*EED
        IF (BP.GT.1.D-10) THEN
          IF (U.GE.BLOW.AND.U.LE.BUPP)
     *      EED=EED+BP1*BHT
        ELSEIF (BP.LT.-1.D-10) THEN
          EED = EED+BP1*DEXP(-(U-BC)**2*COMCOG1)*COMCOG2
        ENDIF
      ENDIF

      IF (ICHECK.EQ.0) THEN
        VELEED = VEL*EED
      ELSE
        VELEED = EED
      ENDIF

      RETURN
      END

*************************************************************

      FUNCTION DIELREC(T0,NDIREC)

cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Calculates rates of dielectronic recombination for        ****
****    Maxwellian distribution only                              ****
**** input: T0 - temperature
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)
      INTEGER ZI,ZI1,ZP,ZPP,Z

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0

      DIMENSION DEGN(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * UB(NIMIN:NIMAX,NTRMS)
      DIMENSION ENRG1(NIMIN:NIMAX,NTRMS)
      DIMENSION NI(NIMIN:NIMAX,NTRMS),NTRM(NIMIN:NIMAX),
     * NTRM0(NIMIN:NIMAX),NATRM(NIMIN:NIMAX),NATRM0(NIMIN:NIMAX),
     * NTOTRM(NIMIN:NIMAX)
      COMMON/R/ ENRG1,UB,DEGN,CIBM
      COMMON/PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /CI/ DELE,CIC,IL,IU
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NATRM0,NTOTRM
      COMMON /MAZZ/ DMAZZ(2:NIMAX,8),GUFAC(NIMIN:NIMAX,0:1,16)

********************************************************
**** Here dielectronic recombination goes only from ****
**** ground state to aggregate OR highest level     ****
********************************************************
      NDIR1=0

      IF (NDIREC.GE.10) THEN
        NDIREC=NDIREC-10
        NDIR1=1
      ENDIF

      ZI1 = ZI + 1
      DIELREC = 0.D0
      NEL = NUCCH - ZI
      IF (ZI.EQ.NUCCH) STOP 
     *  'ERROR in DIELREC: There is NO Diel.Rec. for Z=NUCCH'

      SELECT CASE (NDIREC)

       CASE(1)
**** Burgess-Merts-Cowan-Magee formula ****


      DO K=1,NTRM(ZI1)-1
        IF(CIBM(ZI1,K).GT.-1.D-6)
     *    CYCLE
        HI=(ENRG1(ZI1,1)-ENRG1(ZI1,K))/RY/ZI1/ZI1
        HI1=ZI*ZI*ZI*0.015D0/ZI1/ZI1+1.D0
        HID=HI/HI1
        BETA=ZI1*ZI1*RY/T0
        IF(NI(ZI1,1).EQ.NI(ZI1,K)) THEN
          AD=1.D0/(1.d0+.105d0*ZI1*HI+0.015*ZI1*ZI1*HI*HI) !<--- Burgess
        ELSE
          AD=.5D0/(1.D0+.21D0*ZI1*HI+0.03D0*ZI1*ZI1*HI*HI) !<--- Merts
        ENDIF
        AD=4.8D-11*ABS(CIBM(ZI1,K))*AD
        BD=DSQRT(ZI*HI/(ZI*ZI+13.4D0))*AD
        HIDA=BD*BETA**1.5d0*DEXP(-BETA*HID)
        DIELREC=DIELREC+HIDA*EDEN
      ENDDO

      CASE (2)

*******************************************************
****    Here: Hahn, JQSRT, v.49, No.1, p.81 (1993) ****
*******************************************************

      T=T0/1000  ! <----- In this paper Temp is in keV !!! 

****    alfa(1s)   ****

      A1 = 1230.D0*DEXP(-44.D0/(NUCCH+2.86))/NUCCH**0.14D0
      A2 = 0.0075*(NUCCH+1.D0/NEL)**2
      A3 = 0.0222D0*NUCCH
      RATE1s = A1*DEXP(-A2/T)/T**1.5*DEXP(-A3*(NEL-2)*(NEL-2))
      RATE1s = RATE1s*(6.D0/(4.D0+NEL))**0.9D0*1.D-13
      DIELREC = DIELREC + RATE1s*EDEN
      IF (NDIR1.EQ.1) WRITE (29,'(A,1PE10.3,A,I3,A,F7.3)') 
     *  'Rate1s=',rate1s,' ZI=',ZI,' TkeV=',T
      IF(NEL.LE.2) RETURN

****    alfa(2s)   ****

      Z = NUCCH-2
      IF (NEL.GE.10) GOTO 30
      B1 = 52.D0*(NUCCH/(10+0.011*NUCCH*NUCCH))**.65D0
      B1 = B1*DEXP(-18.D0/(1+Z))
      B2 = 0.0023*Z/(1.D0+0.0015*Z*Z)
      B3 = 0.8D0
      RATE2s = B1*DEXP(-B2/T)/T**1.5*(NEL-2)*(10-NEL)*(NEL+B3)**(-2.5)
      RATE2s = RATE2s*(1.D0+0.3D0/T**0.21)*1d-13
      DIELREC = DIELREC+RATE2s*EDEN
      IF (NDIR1.EQ.1) write(29,*) 'Rate2s=',rate2s,' ZI=',ZI,' TkeV=',T

****    alfa(2p)   ****

30    C1 = 2.15*DEXP(-0.004D0*(Z-35)*(Z-35))*Z**1.8
      C2 = 0.00115*Z*Z*(1.D0-0.003D0*Z)
      C3 = 0.17
      Fc = DEXP(-C3*DABS(NEL-9.6D0))*DSQRT(10.D0/(NEL+1))
      RATE2p = Fc*C1*DEXP(-C2*(1.D0+0.0001/(NEL+1))/T)/T**1.5D0*1d-13
      DIELREC = DIELREC+RATE2p*EDEN
      IF (NDIR1.EQ.1) write(29,*) 'Rate2p=',rate2p,' ZI=',ZI,' TkeV=',T
      IF(NEL.LE.10) RETURN

****    alfa(3s)   ****

      ZP = NUCCH-10
      D1 = 0.16D0*ZP*ZP*DEXP(-0.11D0*ZP)
      D2 = 0.0024D0*ZP*(1.D0-0.01D0*ZP)
      D3 = 6.D0
      RATE3s = D1*DEXP(-D2/T*(1.-0.15*(NEL-10)**(-1.5)))/T**1.5*1d-13
      RATE3s = RATE3s*(NEL-10)*(NUCCH-NEL)/(NEL-D3)
      DIELREC = DIELREC+RATE3s*EDEN
      IF (NDIR1.EQ.1) write(29,*) 'Rate3s=',rate3s,' ZI=',ZI,' TkeV=',T

****    alfa(3p)   ****

      ZP = NUCCH-10
      ZPP = NUCCH-7
      E1 = 0.45*DEXP(ZP/(4.+0.02D0*ZP))/ZP
      E2 = 0.0003*ZPP*ZPP*(1.-0.003*ZPP)
      E3 = 0.02
      RATE3p = E1*DEXP(-E2/T)/T**1.5*DEXP(-E3*(NEL-12)**2)
      RATE3p = RATE3p*(NEL-10)*(NUCCH-10)/8.D0*1D-13
      DIELREC = DIELREC+RATE3p*EDEN
      IF (NDIR1.EQ.1) write(29,*) 'Rate3p=',rate3p,' ZI=',ZI,' TkeV=',T

      IF(NEL.LE.13) THEN
        RETURN
      ELSE
        STOP 'ERROR in DIELREC: Number of electrons > 13 !!!'
      ENDIF

      CASE (3)
**** P. Mazzotta et al, A&ASS, 133, 403 (1998)
       DO K = 1,4
         DIELREC = DIELREC + DMAZZ(ZI1,K)*DEXP(-DMAZZ(ZI1,K+4)/T0)
       END DO
       DIELREC = DIELREC/T0**1.5D+00*EDEN

      CASE (4)
**** M.F. Gu, ApJ, 590, 1131 (2003)
       DO KDN = 0,1
         DO K = 1,8
           DIELREC = DIELREC + 
     *       GUFAC(ZI1,KDN,K+8)*GUFAC(ZI1,KDN,K)**1.5D0*
     *       DEXP(-GUFAC(ZI1,KDN,K)/T0)
         END DO
       END DO
       DIELREC = 1D-10*DIELREC/T0**1.5D+00*EDEN ! 1e-10 is Gu's coeff

      END SELECT



      RETURN
      END

**********************************************************************

      FUNCTION SVFMI(U)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This function calculates sigma*v for multiple ionization 
****    for consequent averaging over electron energy distribution
**** input: U - energy
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)

      INCLUDE 'param.inc'

      INTEGER ZI
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /MLTION/ CONSTMI,MMI
      COMMON /IX/ TC,TC32,IX
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2

      X = U/DELE
      SGM = CONSTMI*DLOG(X)/X**1.4D0
      SGM = SGM*(1.D0-2.D0*DEXP(-.7D0*X))
      IF(SGM.GT.SMX) SGM = SMX
      VEL = 5.93D7*DSQRT(U)
      IF (IBP.EQ.0) THEN
        EED = 1.9028317D-8*VEL
        EED = EED*DEXP(-U/TC)/TC32
      ELSEIF (IBP.EQ.1) THEN
        EED=BHT
      ELSEIF (IBP.EQ.2) THEN
        EED = DEXP(-(U-BC)**2*COMCOG1)*COMCOG2
      ENDIF
      SVFMI=SGM*VEL*EED
      IF (U.LT.DELE) SVFMI=0.D0
      IF(SVFMI.LT.0.D0) THEN
        PRINT  '(''SVFMI IS NEGATIVE for Z='',i4,''; m='',I4)', zi,MMI
        STOP 'ERROR in SVFMI: negative cross section'
      ENDIF 

      RETURN

      END

************************************************************************

      FUNCTION DICAPT(ZI,IU,IL,BSMP1)

******************************************************************
****  Rate of dielectronic capture with account of T2 or beam **** 
****
****  NOT A REAL INTEGRATION!!!  
******************************************************************

      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER ZI
      REAL*4 BSMP1

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0,PION

      CHARACTER QNMB*14
      DIMENSION A1(NIMIN:NIMAX),B1(NIMIN:NIMAX),C1(NIMIN:NIMAX),
     * KSI(NIMIN:NIMAX,NTRMS)
     * ,KSIN(NIMIN:NIMAX,NTRMS)
c     * ,BSMP(NIMIN:NIMAX,NTRMS,NTRMS,4)
      DIMENSION ENRG(NIMIN:NIMAX,NTRMS),DEGN(NIMIN:NIMAX,NTRMS),
     * CIBM(NIMIN:NIMAX,NTRMS)
     * ,ENRG1(NIMIN:NIMAX,NTRMS)
      COMMON /IONIZ/ A1,B1,C1,KSI,KSIN
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     *              ,TEV232,RADIUS
      COMMON /BEAM/ BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2
      COMMON /PI/ PION(NIMIN:NIMAX),QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG

      HBAR2P = 4.13567D-15
      U = ENRG(ZI,IL) - (ENRG1(ZI,1)+ENRG(ZI+1,IU)) !<--- free electron energy

c      U = ENRG(ZI,IL) - (PION(ZI)+ENRG(ZI+1,IU)) !<--- free electron energy, IP lowering ignored for AI



      IF (U.LT.0.D0) THEN 
        IF (NDEBUG.GT.0.AND.NDEBUG.NE.9) THEN
          WRITE(12,'(A,I3,I7,I7,2x,1pE12.5)') '-- Negative energy for DICAPT: Z IL IU',ZI,IL,IU,U
          WRITE(12,'(F12.3,2X,F12.3,2X,F12.3)') ENRG(ZI,IL),PION(ZI),ENRG(ZI+1,IU)
        ENDIF
        U = 1.0D0 ! U cancels out in the final product AA*EED*VEL for Maxwellian (not for beam)
      ENDIF

      AA = HBAR2P*DEGN(ZI,IL)/DEGN(ZI+1,IU)*8.79D-17/2.D0*13.6057/U*BSMP1
      VEL = 5.93D7*DSQRT(U)
      EED = 1.9028317D-8*VEL*DEXP(-U/TEV)/TEV32

      IF (PT2.GT.1.D-10) 
     *  EED = (1-PT2)*EED+PT2*1.9028317D-8*VEL*DEXP(-U/TEV2)/TEV232
      IF (BP1.GT.1.D-10) THEN
        EED = (1.D0-BP1)*EED
        IF (BP.GT.1.D-20) THEN
          IF (U.GE.BLOW.AND.U.LE.BUPP) EED = EED+BP1*BHT
        ELSEIF (BP.LT.-1.D-20) THEN
          EED = EED+BP1*DEXP(-(U-BC)**2*COMCOG1)*COMCOG2
        ENDIF
      ENDIF
      
      DICAPT = AA*EED*VEL
      RETURN

      END

****************************************************************************

      FUNCTION RATES(XLOW,XUPP,CMETH,EXTSVF,LOGBM)

*************************************************************
****  calculates rates for all processes, splitting      ****
****  for (i) low energy region, (ii) high energy region ****
****  (iii) second-Maxw, and (iv) beam                   ****
*************************************************************

      IMPLICIT REAL*8 (A-H,O-Z)
      EXTERNAL SVFI3B,SVFX,SVFRR,SVFMI,SVFHX,SVFHX1,SVFPI

      INCLUDE 'param.inc'

      DIMENSION Te_rad(5),Dil_fact(5)
      INTEGER ZI,NEVAL
      LOGICAL LOGBM
      CHARACTER CMETH*(*),FAULT(4)*8,EXTSVF*(*)
      DIMENSION YUW(NDIF4),IYUW(NDIF)
      COMMON /TOLER/ TOLII,TOLSI,TOLSM
      COMMON /IX/ TC,TC32,IX
      COMMON /BEAM/ BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /IONCOM/ CI3BI,CI3BR
      COMMON /COMCOE/ COMCOE,CKRAM,COMCOG1,COMCOG2
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /PLANCK/ TE_RAD,DIL_FACT,PLANCK,TEMPLN,npc

      DATA FAULT /'Infinite','Finite','2nd-Maxw','Beam'/

      EPSABS = 1.D-50

10    CONTINUE

      RATES  = 0.D0
      RATEB  = 0.D0
      RATE2  = 0.D0
      RATEM1 = 0.D0
      RATEM2 = 0.D0
c       IF (XUPP > 5.D0*TC) THEN
c         XUPP50 = XUPP/5.
c      ELSE
c         XUPP50 = XUPP *2.D0
c      ENDIF
      XUPP50 = XUPP*10.D0
c      XUPP50 = XUPP

      IFAIL=-1

      K=1
      IFAIL=-1


      IF (DABS(BP1+PT2-1.D0).GT.1D-12) THEN
c        CALL D01AMF(EXTSVF,XUPP,1,1.D-20,TOLII,RATEM1,ERREST
c     *    ,YUW,NDIF4,IYUW,NDIF,IFAIL)
      
c ----- NETLIB ------

      SELECT CASE (EXTSVF)
        CASE ('SVFPI')
         CALL DQAGI(SVFPI,XUPP50,1,EPSABS,TOLII,RATEM1,ERREST,
     *    NEVAL,IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFI3B')
         CALL DQAGI(SVFI3B,XUPP50*2.,1,EPSABS,TOLII,RATEM1,ERREST,
     *    NEVAL,IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFX')
         CALL DQAGI(SVFX,XUPP50*5.,1,EPSABS,TOLII,RATEM1,ERREST,
     *    NEVAL,IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFHX')
         CALL DQAGI(SVFHX,XUPP50,1,EPSABS,TOLII,RATEM1,ERREST,
     *    NEVAL,IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFHX1')
         CALL DQAGI(SVFHX1,XUPP50,1,EPSABS,TOLII,RATEM1,ERREST,
     *    NEVAL,IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFRR')
         CALL DQAGI(SVFRR,XUPP50,1,EPSABS,TOLII,RATEM1,ERREST,
     *    NEVAL,IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFMI')
         CALL DQAGI(SVFMI,XUPP50,1,EPSABS,TOLII,RATEM1,ERREST,
     *    NEVAL,IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
      END SELECT

        IF (IFAIL.NE.0) GOTO 1332 ! now increas the upplim
        IF (RATEM1.GT.1d+300) THEN
          PRINT *,'RATEM1 > 1D+300 in ',CMETH,' and IFAIL='
     *             ,IFAIL
          RATEM1=0D0
        ENDIF
      ENDIF

      k=2

      IF (DABS(BP1+PT2-1.D0).GT.1D-12) THEN

        IFAIL=1

c        RATEM2 = D01AHF(XLOW,XUPP,TOLII,NPTS,RERR,EXTSVF,0,IFAIL)

c --- NETLIB ---


        SELECT CASE (EXTSVF)
          CASE ('SVFPI')
            CALL DQAG(SVFPI,XLOW,XUPP50,EPSABS,TOLII,5,RATEM2,ABSERR,NPTS,
     *       IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
c        print*,IL,IU,RATEM2,XLOW,XUPP,XUPP50
          CASE ('SVFI3B')
            CALL DQAG(SVFI3B,XLOW,XUPP50,EPSABS,TOLII,5,RATEM2,ABSERR,NPTS,
     *       IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
          CASE ('SVFX')
            CALL DQAG(SVFX,  XLOW,XUPP50,EPSABS,TOLII,5,RATEM2,ABSERR,NPTS,
     *       IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
          CASE ('SVFHX')
            CALL DQAG(SVFHX, XLOW,XUPP50,EPSABS,TOLII,5,RATEM2,ABSERR,NPTS,
     *       IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
c       print*,IL,IU,RATEM2,XLOW,XUPP,XUPP50
          CASE ('SVFHX1')
            CALL DQAG(SVFHX1,XLOW,XUPP50,EPSABS,TOLII,5,RATEM2,ABSERR,NPTS,
     *       IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
          CASE ('SVFRR')
            CALL DQAG(SVFRR, XLOW,XUPP50,EPSABS,TOLII,5,RATEM2,ABSERR,NPTS,
     *       IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
          CASE ('SVFMI')
            CALL DQAG(SVFMI, XLOW,XUPP50,EPSABS,TOLII,5,RATEM2,ABSERR,NPTS,
     *       IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        END SELECT

        IF(IFAIL.NE.0) GOTO 1332

        IF(RATEM2.GT.1d+300) THEN
          PRINT *,'RATEM2 > 1D+300 in ',CMETH,' for zi=',zi,
     *     ' and il=',il
          RATEM2=0D0
        ENDIF
      ENDIF

      IF (PT2.GT.1.D-10) THEN
        k=3
        TC=TEV2
        TC32=TEV232
        CI3BR = CI3BR/TEV232*TEV32
        COMCOE = COMCOE/TEV232*TEV32
        IFAIL=1
        XLOW100=DMAX1(XLOW*100,TC*10)
c        RATE2 = D01AHF(XLOW,XLOW100,TOLII,NPTS,RERR,EXTSVF,0,IFAIL)

c --- NETLIB ---

      SELECT CASE (EXTSVF)
        CASE ('SVFI3B')
          CALL DQAG(SVFI3B,XLOW,XLOW100,EPSABS,TOLII,5,RATE2,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFX')
          CALL DQAG(SVFX,  XLOW,XLOW100,EPSABS,TOLII,5,RATE2,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFHX')
          CALL DQAG(SVFHX, XLOW,XLOW100,EPSABS,TOLII,5,RATE2,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFHX1')
          CALL DQAG(SVFHX1,XLOW,XLOW100,EPSABS,TOLII,5,RATE2,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFRR')
          CALL DQAG(SVFRR, XLOW,XLOW100,EPSABS,TOLII,5,RATE2,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFMI')
          CALL DQAG(SVFMI, XLOW,XLOW100,EPSABS,TOLII,5,RATE2,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
      END SELECT

        IF(IFAIL.NE.0) GOTO 1332
        TC=TEV
        TC32=TEV32
        CI3BR = CI3BR/TEV32*TEV232
        COMCOE = COMCOE/TEV32*TEV232
      ENDIF

      IF(LOGBM) GOTO 1331

      k=4
      IF (BP.GT.1.D-20) THEN
        IBP=1
        IFAIL=1
c        RATEB = D01AHF(BLOW,BUPP,TOLII,NPTS,RERR,EXTSVF,0,IFAIL)

c --- NETLIB ---

      SELECT CASE (EXTSVF)
        CASE ('SVFI3B')
          CALL DQAG(SVFI3B,BLOW,BUPP,EPSABS,TOLII,5,RATEB,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFX')
          CALL DQAG(SVFX,BLOW,BUPP,EPSABS,TOLII,5,RATEB,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFHX')
          CALL DQAG(SVFHX,BLOW,BUPP,EPSABS,TOLII,5,RATEB,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFHX1')
          CALL DQAG(SVFHX1,BLOW,BUPP,EPSABS,TOLII,5,RATEB,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFRR')
          CALL DQAG(SVFRR,BLOW,BUPP,EPSABS,TOLII,5,RATEB,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFMI')
          CALL DQAG(SVFMI,BLOW,BUPP,EPSABS,TOLII,5,RATEB,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
      END SELECT


      ELSEIF (BP.LT.-1.D-20) THEN
        IBP=2
        IFAIL=1
c        RATEB = D01AHF(BLOW,BUPP,TOLII,NPTS,RERR,EXTSVF,0,IFAIL)
c --- NETLIB ---

      SELECT CASE (EXTSVF)
        CASE ('SVFI3B')
          CALL DQAG(SVFI3B,BLOW,BUPP,EPSABS,TOLII,5,RATEB,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFX')
          CALL DQAG(SVFX,BLOW,BUPP,EPSABS,TOLII,5,RATEB,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFHX')
          CALL DQAG(SVFHX,BLOW,BUPP,EPSABS,TOLII,5,RATEB,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFHX1')
          CALL DQAG(SVFHX1,BLOW,BUPP,EPSABS,TOLII,5,RATEB,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFRR')
          CALL DQAG(SVFRR,BLOW,BUPP,EPSABS,TOLII,5,RATEB,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
        CASE ('SVFMI')
          CALL DQAG(SVFMI,BLOW,BUPP,EPSABS,TOLII,5,RATEB,ABSERR,NPTS,
     *      IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
      END SELECT


      ENDIF
      IF(IFAIL.NE.0) GOTO 1332

      IBP=0
1331  RATES = (1.D0-BP1-PT2)*(RATEM1+RATEM2) + BP1*RATEB + PT2*RATE2 
c     *        + RATEP1 + RATEP2
      RETURN

**** if there are problems in integrals... ****
1332  CONTINUE

      RATES=0.d0
      if (NDEBUG.GT.0) write (12,'(A,A,i3,i7,i7)') 'Rate zeroed: ',CMETH,zi,il,iu
      return

      IF (NDEBUG .EQ. 1) THEN
        PRINT *,' %% IFAIL =',IFAIL,' for ',FAULT(k),' in ',CMETH
        PRINT *,'Z=',ZI,' * IL=',IL,' *  IU=',IU
        STOP '   Look at subroutine RATES...'
        PRINT *,'  cycling RATES...'
      ENDIF
      XUPP = XUPP*2D0            ! rescaling the upper limit for (in)finite
      GOTO 10

      END

*******************************************************

      SUBROUTINE SATSP(MES,FNAME,ISPCTR,ITOTLN)

****   calculates synthetic spectra with account of optical thickness
****   spectrum = N*A*hv
**** output parameters: SPECTR

      IMPLICIT REAL*8 (A-H,O-Z)
      EXTERNAL VOIGT


      INCLUDE 'param.inc'

      INTEGER ZI
      LOGICAL LOPEN

      CHARACTER*(*) FNAME
      CHARACTER QNMB*14,ERRMSG*100

      REAL*4 DEGN,CIBM,DEGN0,PION
c      REAL*4 PROBRR,PROBEX,PRAD,PROBDR,PICOR

      DIMENSION NZ(NIMIN:NIMAX),POP(NDIM),ENEAR(NIMIN:NIMAX,NTRMS)
      DIMENSION ENRG(NIMIN:NIMAX,NTRMS),DEGN(NIMIN:NIMAX,NTRMS),
     * CIBM(NIMIN:NIMAX,NTRMS)
     * ,NI(NIMIN:NIMAX,NTRMS),PION(NIMIN:NIMAX),
     * ENRG1(NIMIN:NIMAX,NTRMS),
     * NTOTRM(NIMIN:NIMAX)
      DIMENSION NTRM(NIMIN:NIMAX),NTRM0(NIMIN:NIMAX),NATRM(NIMIN:NIMAX)
     *          ,NATRM0(NIMIN:NIMAX)
      DIMENSION PICOR(NIMIN:NIMAX),
     * PROBRR(NIMIN:NIMAX,NTRMS,NTRMS)
      DIMENSION PROBEX(NIMIN:NIMAX,NTRMS,NTRMS),PROBPEX(NIMIN:NIMAX,NTRMS,NTRMS)
     * ,PRAD(NIMIN:NIMAX,NTRMS*(NTRMS-1)/2),PROBDR(NIMIN:NIMAX,1)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS),
     * NAGNAG(NIMIN:NIMAX)
      DIMENSION SPECTR(ISPCTR),SPECTR1(ISPCTR),PP(ISPCTR),ABC(ISPCTR)

      DIMENSION SPLIT(:,:),SPECZ(:,:),ABCZ(:,:)
      ALLOCATABLE SPLIT,SPECZ,ABCZ

      COMMON /NZ/ NUCCH,NZ,NMIN(NIMIN:NIMAX)
      COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NATRM0,NTOTRM
      COMMON /PI/ PION,QNMB(NIMIN:NIMAX,NTRMS)
      COMMON /DMTRM/ NM1,NM2,NMT
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /CT/ T,TEND
      COMMON /Z/COKRA,RY,PI,EI,ZI
      COMMON /CI/ DELE,CIC,IL,IU
      COMMON /DMNSN/ NDIM1
      COMMON /NINP/ TINI,DT,NAGGOUT,Ndt,NCROSS,NDDEP,NDIREC,NMNPP,NOPAC
     * ,NSPECT,NSPZ,NEED
      COMMON /NAG/ NAGGROUT,NAGNAG
      COMMON /CE/ PRAD,PICOR,PROBEX,PROBPEX,PROBRR,PROBDR
      COMMON /IX/ TC,TC32,IX
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /NNION/NNION(NIMIN:NIMAX,NATRMS)
      COMMON /EFFTMP/EFFTMP,EFFRAD,GAMINS,NOSPCT,IPROWD,NEXCL,ILNSPL
      COMMON /INTEGR/ AMAT(NDIM,NDIM)
      COMMON /POP/POP /ZMEAN/ZMEAN,Z2MEAN,Z2ION,ELOSST,RLOSST,RRLOST
      COMMON /ENEAR/ ENEAR

      IF (FNAME.EQ.'') THEN
        OPEN (19,FILE='SPECTR.INP')
      ELSE 
        OPEN (19,FILE=FNAME)
      ENDIF
      
! zeroing arrays
      SPECTR = 0.D0
      SPECTR1 = 0.D0
      ABC = 0.D0

      
      VELGHT = 2.99792458D10
      PI     = 3.1415926D0
      SQPI   = DSQRT(PI)
      SQPI1  = 1.D0/SQPI
      SQLN2  = DSQRT(DLOG(2.D0))
      SIMPS = 2.D0         ! SIMPS is used to deal with the Simpson formula integrating profile
        
      INTONL = 0
      
! allocate arrays for spectra

      IF (ILNSPL.EQ.1) THEN
        ALLOCATE(SPLIT(ITOTLN+1,ISPCTR),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('SPLIT',IFLAG,ERRMSG)
        SPLIT = 0.D0
      ENDIF

! allocate arrays for spectra of different ions
      IF (NSPZ.EQ.1) THEN

        ALLOCATE(SPECZ(NIMIN:NIMAX,ISPCTR),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('SPECZ',IFLAG,ERRMSG)
        SPECZ  = 0.D0

        ALLOCATE(ABCZ(NIMIN:NIMAX,ISPCTR),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('ABCZ',IFLAG,ERRMSG)
        ABCZ  = 0.D0

      ENDIF


c ---- start working with the input file ---

      READ (19,*) AMASS, WLOW, WUPP, NPOINTS

! produce intint.dat if WLOW negative
      IF (WLOW.LT.0) THEN 
        INTONL = 1
        WLOW = -WLOW
      ENDIF

c      NPOINTS = IABS(NPOINTS)
      DELTA   = (WUPP-WLOW)/(IABS(NPOINTS)-1.D0)

      COEF0 = 4.9184D-58        ! 2h/c^2/c -- last c comes from v -> lambda
                                ! transformation

! checking whether intint.dat exists
      INQUIRE (UNIT=26,OPENED=LOPEN)
      IF (LOPEN) THEN 
        WRITE (26,'(1Pe16.8,$)') T
        WRITE (25,'(1Pe16.8,$)') T
      ENDIF      

*****************************************
****    main loop over SPECTR.INP    ****       

      LN = 0

      DO              ! actually read until the end of file reached
                      ! or N1=0
        READ (19,*,END=10,ERR=10) N1,NU,NL,PART,WL,EINST
        

*** new numeration for autoionizing states

*****************************************************************
*** importantly, SPECTR.INP does not know about IP lowering and
*** possible disappearance of states, therefore NTRM0
*****************************************************************

        IF (DABS(PART).LT.1.D-10) CYCLE
        IF (DABS(WL).LT.WLOW.OR.DABS(WL).GT.WUPP) CYCLE
        IF (NU.GT.NTOTRM(N1).OR.NL.GT.NTOTRM(N1)) CYCLE
        IF (NU.GT.NTRM(N1).AND.NU.LE.NTRM0(N1)) CYCLE
        IF (NL.GT.NTRM(N1).AND.NL.LE.NTRM0(N1)) CYCLE

        IF (NU.LT.0) NU = NTRM0(N1) - NU
        IF (NL.LT.0) NL = NTRM0(N1) - NL
        IF (NU.GT.NTRM0(N1)) NU = NU - NTRM0(N1) + NTRM(N1)
        IF (NL.GT.NTRM0(N1)) NL = NL - NTRM0(N1) + NTRM(N1)

! counting lines
        LN = LN + 1
        IF (N1.EQ.0) EXIT

**** line from the aggregate
        IF (PART .LT. 0.D0) PART = -PART/DEGN(N1,NU)

**** if only intensities are required: only top WL < 0
c        IF (INTONL.EQ.1) THEN
c          TMPINT = POP(NMT(N1,NU))*PART*EINST
c          WRITE (26,'(1x,1pe11.4,$)') TMPINT
c          WRITE (25,'(1x,1pe14.4,$)') TMPINT
c        ENDIF

        IF (NPOINTS.LT.0) CYCLE
        
        NINTGR = 0

        IF (WL.LT.0.D0) THEN
          NINTGR = 1
          WL = -WL
        ENDIF

! line center in frequency
        SIG0 = VELGHT/WL*1D8     !!! SIG is frequency, not 1/lambda!

        GAMMA = 3.844D-5 * DSQRT(EFFTMP*TEV/DABS(AMASS)) * SIG0   ! Doppler HWHM

        IF (NOPAC.LT.0) THEN
          GAMMAN = EINST          !/1d4               ! natural HWHM
        ELSE
          GAMMAN = DMIN1(                             ! natural + collisional HWHM
     *              (DABS(AMAT(NMT(N1,NU),NMT(N1,NU)))+
     *               DABS(AMAT(NMT(N1,NL),NMT(N1,NL)))),
     *               DMIN1(ENEAR(N1,NU),ENEAR(N1,NL)))
        ENDIF

		GAMMAN = GAMMAN/4.D0/PI
		
        DAMP = GAMMAN/GAMMA*SQLN2           ! damping constant

        ALP = POP(NMT(N1,NU))/DEGN(N1,NU)*DEGN(N1,NL)/POP(NMT(N1,NL))
        ALP = ALP/(1.D0-ALP)
        
! effective ion density
        IF (IABS(NOPAC).EQ.2) THEN
          EFFION = EDEN/ZMEAN
        ELSE
          EFFION = ADEN
        ENDIF

*** it is important that all these formulas DO NOT have an
*** explicit dependence on the PART2, that is, the fraction of the lower
*** state fine structure in the lower term because the Einstein coefficient
*** already includes this information!
c        TAU0 = DSQRT(AMASS/EFFTMP/TEV)*1.34D-12*EFFION*
c     *    EINST*1.499D-16*WL*WL*DEGN(N1,NU)*PART/DEGN(N1,NL)*      ! oscillator strength
c     *    WL*8.06554*1D-5                                          ! energy**(-1) in eV

       TAU0 = 0.02654D0*EINST*1.499D-16*WL*WL*DEGN(N1,NU)*PART/DEGN(N1,NL)*
     *    SQLN2/GAMMA/SQPI*EFFION

       TAU0 = TAU0*(POP(NMT(N1,NL))
     *    -DEGN(N1,NL)/DEGN(N1,NU)*POP(NMT(N1,NU)))

c*** the following factor of 2 reflects the difference in
c*** calculation of the optical depth for escape factor and 
c*** the synthetic spectrum: for the latter, all length of plasma contrubutes,
c*** while for the former the smallest RADIUS, not diameter, is the
c*** characteristic quantity
c        TAU0 = TAU0*2.D0

*** variable EFFRAD is the ratio of the plasma DIAMETER in the direction of view
*** to the smallest plasma radius RADIUS, the latter determines the
*** escape factor needed for calculation of populations
        IF (EFFRAD.GT.0.D0) THEN
          CURR_LENGTH = RADIUS*EFFRAD
        ELSE
          CURR_LENGTH = DABS(EFFRAD)
        ENDIF
        
        TAU0 = TAU0*CURR_LENGTH

        IF (TAU0.GT.0.1D0) WRITE (12,'(I3,2I7,F9.3,1X,a,1PE10.3)') 
     *   N1,NU,NL,WL,' tau =',TAU0 * VOIGT(0.D0,DAMP)
      
c        IF (TAU0.GT.0.1D0) THEN
c           PRINT*,N1,NU,NL,WL,POP(NMT(N1,NL)),POP(NMT(N1,NU)),
c     *        ' tau=',TAU0, TAU0 * VOIGT(0.D0,DAMP)
c        ENDIF
        SPINT = 0.D0

*** calculate the limits for a line profile
        KLOW = 1
        KUPP = NPOINTS

*** remove very far wings
        IF (IPROWD.NE.0.AND.ILNSPL.EQ.0) THEN
          KLOW = 
     *     MAX0(KLOW,INT((VELGHT*1D8/(SIG0+IPROWD*GAMMA)-WLOW)/DELTA+1))
          KUPP = 
     *     MIN0(KUPP,INT((VELGHT*1D8/(SIG0-IPROWD*GAMMA)-WLOW)/DELTA+1))
        ENDIF
        
c        VZERO = 1.D0/VOIGT(0.D0,DAMP)
        
        CEALP = COEF0*ALP
         
        DO K1=KLOW,KUPP   ! from lowest to highest wavelengths...but calculation is done for frequencies

          SIG   = VELGHT*1D8/(WLOW + (K1-1)*DELTA)   ! current frequency
          VNU   = DABS((SIG-SIG0)/GAMMA)*SQLN2
          POINT = VOIGT(VNU,DAMP)

          EXPUP = TAU0*POINT

!--------------------------
! to speed up
          IF (DABS(EXPUP).GT.1D-3) THEN
            SP0 = CEALP*SIG**5*(1.D0-DEXP(-EXPUP))
           ELSE
            SP0 = CEALP*SIG**5*EXPUP*(1.D0-EXPUP*0.5D0)          ! just Tailor
          ENDIF
!--------------------------

          SP0 = SP0*1D-8                            !  from cm to Angstroms on wavelength scale

          IF (ILNSPL.EQ.1) THEN 
            SPLIT(LN,K1) = SP0
            SPLIT(ITOTLN+1,K1) = SPLIT(ITOTLN+1,K1)+SP0
          ENDIF

          SPECTR(K1) = SPECTR(K1) + SP0


          ABCCUR = 0.D0

          ABCCUR = EXPUP/CURR_LENGTH

          ABC(K1) = ABC(K1) + ABCCUR

c --- for a particulat Z          
          IF (NSPZ.EQ.1) THEN
            SPECZ(N1,K1) = SPECZ(N1,K1) + SP0
            ABCZ(N1,K1)  = ABCZ(N1,K1) + ABCCUR
          ENDIF
          
          IF (NINTGR.EQ.1.AND.MES.EQ.0) THEN ! calculating the integral intensity uner the profile
            SPINT = SPINT + 0.33333333D+00*SIMPS*SP0*DELTA      
            SIMPS = 6.D0 - SIMPS
          ENDIF         

        ENDDO


        IF (LOPEN.AND.NINTGR.EQ.1) THEN
          WRITE (26,'(1x,1pe11.3,$)') SPINT
          WRITE (25,'(1x,1pe14.7,$)') SPINT
        ENDIF
        
        NINTGR = 0

      ENDDO
        
        
c10    IF ((LOPEN.AND.NINTGR.EQ.1.AND.MES.EQ.0).OR.INTONL.EQ.1) THEN
10    IF (LOPEN) THEN 
        WRITE (26,*)
        WRITE (25,*)
      ENDIF
c      ENDIF

      CLOSE (19)

! ---------------------------------
**** instrumental width (convolution)
**** GAMINS > 0: GAUSS; GAMINS < 0: LORENTZ

      IF (GAMINS.GT.1.D-6) THEN  
        WRITE(*,'(A,1PD8.1)') 'Instrumental GAUSS width added: ',
     *    GAMINS
        GAMINS0 = GAMINS/1.6651    ! from FWHM to gauss function
        DO KCONV = 1,NPOINTS
          WLFIX = WLOW+(KCONV-1)*DELTA
          DO KCONV1 = 1,NPOINTS
            WLVAR = WLOW+(KCONV1-1)*DELTA
            SPECTR1(KCONV) = SPECTR1(KCONV) + SPECTR(KCONV1)*DELTA
     *        /GAMINS0*SQPI1*DEXP(-(WLFIX-WLVAR)**2/GAMINS0/GAMINS0)
          ENDDO
        ENDDO
        SPECTR = SPECTR1
      ELSE IF (GAMINS.LT.-1.D-6) THEN
        GAMINS = - GAMINS
        WRITE(*,'(A,1PD8.1)') 'Instrumental LORENTZ width added: ',
     *    GAMINS
        DO KCONV = 1,NPOINTS
          WLFIX = WLOW+(KCONV-1)*DELTA
          DO KCONV1 = 1,NPOINTS
            WLVAR = WLOW+(KCONV1-1)*DELTA
            SPECTR1(KCONV) = SPECTR1(KCONV) + SPECTR(KCONV1)*DELTA
     *        *GAMINS/2.D0/PI/((WLFIX-WLVAR)**2+GAMINS*GAMINS/4.D0)
          ENDDO
        ENDDO
        SPECTR = SPECTR1
      ENDIF

! ---------------------------------


c ----- spectrum.dat: erg/cm2/s/A/sr -----NO! I think it is erg*cm/s/atom/A/sr -- no: first is correct
c ----- spectrumE.dat: erg/cm3/s/eV  -----NO! I think it is erg*/s/atom/eV  -- no: first is correct

      IF (NOSPCT.GT.0) THEN
        DO K=1,NPOINTS
          IF (SPECTR(K).GT.1.D-100) THEN
           WLCUR =  WLOW+(K-1)*DELTA
           WRITE (16,'(1PE15.8,2X,1PE11.4E3)') WLCUR, SPECTR(K)
           WRITE (17,'(1PE15.8,2X,1PE11.4E3)') 12398.4194D0/WLCUR, 
     *       SPECTR(K)*WLCUR*WLCUR/12398.4194D0*4.D0*PI/CURR_LENGTH
           WRITE (18,'(1PE15.8,2X,1PE11.4E3)') 12398.4194D0/WLCUR,ABC(K)
          ENDIF
        ENDDO
        
        IF (NSPZ.EQ.1) THEN
        
          DO KZ = NIMIN,NIMAX
            WRITE (16,*)
            WRITE (16,'(A5,I2)') '# Z =',KZ
            WRITE (17,*)
            WRITE (17,'(A5,I2)') '# Z =',KZ
            WRITE (18,*)
            WRITE (18,'(A5,I2)') '# Z =',KZ
            DO KZ1=1,NPOINTS
             IF (SPECZ(KZ,KZ1).GT.1.D-100) THEN
c  -------- print lambda, int(lamb), energy[eV], int(enrg)              
              WLCUR =  WLOW+(KZ1-1)*DELTA
              WRITE (16,'(1PE15.8,2X,1PE11.4E3)') WLCUR, SPECZ(KZ,KZ1)
              WRITE (17,'(1PE15.8,2X,1PE11.4E3)') 12398.4194D0/WLCUR, 
     *          SPECZ(KZ,KZ1)*WLCUR*WLCUR/12398.4194D0*4.D0*PI/CURR_LENGTH
              WRITE (18,'(1PE15.8,2X,1PE11.4E3)') 12398.4194D0/WLCUR, ABCZ(KZ,KZ1)
             ENDIF
            ENDDO
          ENDDO
          
          DEALLOCATE(SPECZ,STAT=IFLAG,ERRMSG=ERRMSG)
          CALL CHDALL('SPECZ',IFLAG,ERRMSG)
          DEALLOCATE(ABCZ,STAT=IFLAG,ERRMSG=ERRMSG)
          CALL CHDALL('ABCZ',IFLAG,ERRMSG)
        
        ENDIF

      ENDIF
      
**** output of all line contributions ****
      IF (ILNSPL.EQ.1) THEN
        OPEN (19,FILE='lines.spc')
        DO K = 1,NPOINTS
          WRITE (19,123) WLOW+(K-1)*DELTA,
     *       (SPLIT(LLN,K),LLN=1,IcLN+1)
        ENDDO
        CLOSE (19)
        DEALLOCATE(SPLIT,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('SPLIT',IFLAG,ERRMSG)
      ENDIF
123   FORMAT (1PE14.7,4X,1000(1PE13.4))

      RETURN
      END

************************************************************************

      REAL*8 FUNCTION VOIGT(X,Y)

**********************************************************
* the subroutine calculating the Voigt profile was       *
* taken from S.R.Drayson, JQSRT, v.16, pp.611-614, 1976  *
* ATTENTION: this function is normalized to the          *
* square root of PI!!!
**********************************************************

      IMPLICIT REAL*8 (A-H,O-Z)
      REAL B(22),RI(15),XN(15),YN(15),D0(25),D1(25),D2(25),D3(25),
     *  D4(25),HN(25),XX(3),HH(3),NBY2(19),C(21)
      DATA B/0.,.7093602E-7,.0,.0,.0,.0,.0,.0,.0,.0,.0,.0,.0,.0,.0,.0,
     *.0,.0,.0,.0,.0,.0/
     1,XN/10.,9.,2*8.,7.,6.,5.,4.,7
     1*3./,YN/3*.6,.5,2*.4,4*.3,1.,.9,.8,2*.7/,
     2H/.201/,XX/.5246476,1.65068,.7071068/,HH
     3/.2562121,.2588268E-1,.2820948/,NBY2/9.5,9.,8.5,8.,7.5,7.,6.5
     4,6.,5.5,5.,4.5,4.,3.5,3.,2.5,2.,1.5,1.,.5/,    C/.7093602E-7,-.251
     58434E-6,.8566874E-6,-.2787638E-5,.866074E-5,-.2565551E-4,.7228775E
     6-4,-.1933631E-3,.4899520E-3,-.1173267E-2,.2648762E-2,-.5623190E-2,
     7.1119601E-1,-.2084976E-1,.3621573E-1,-.5851412E-1,.8770816E-1,-.12
     81664,.15584,-.184,.2/

      DO I=1,15
        RI(I)=-I/2.
      ENDDO

      DO I=1,25
        HN(I)=H*(I-.5)
        CO=4.*HN(I)*HN(I)/25.-2.
        DO J=2,21
          B(J+1)=CO*B(J)-B(J-1)+C(J)
        ENDDO
        D0(I)=HN(I)*(B(22)-B(21))/5.
        D1(I)=1.-2.*HN(I)*D0(I)
        D2(I)=(HN(I)*D1(I)+D0(I))/RI(2)
        D3(I)=(HN(I)*D2(I)+D1(I))/RI(3)
        D4(I)=(HN(I)*D3(I)+D2(I))/RI(4)
      ENDDO
104   IF (X-5.) 105,112,112
105   IF (Y-1.) 110,110,106
106   IF (X.GT.1.85*(3.6-Y)) GO TO 112

      IF (Y.LT.1.45) GO TO 107
      I=Y+Y
      GO TO 108
107   I=11.*Y
108   J=X+X+1.85
      MAX=XN(J)*YN(I)+.46
      MIN=MIN0(16,21-2*MAX)
      
      UU=Y
      VV=X
      DO J=MIN,19
        U=NBY2(J)/(UU*UU+VV*VV)
        UU=Y+U*UU
        VV=X-U*VV
      ENDDO
      VOIGT=UU/(UU*UU+VV*VV)/1.772454
      RETURN
110   Y2=Y*Y
      IF (X+Y.GE.5.) GO TO 113
      
      N=X/H
      DX=X-HN(N+1)
      U=(((D4(N+1)*DX+D3(N+1))*DX+D2(N+1))*DX+D1(N+1))*DX+D0(N+1)
      V=1.-2.*X*U
      
      VV=DEXP(Y2-X*X)*DCOS(2.*X*Y)/1.128379-Y*V
      UU=-Y
      MAX=5.+(12.5-X)*.8*Y
      DO I=2,MAX,2
        U=(X*V+U)/RI(I)
        V=(X*U+V)/RI(I+1)
        UU=-UU*Y2
        VV=VV+V*UU
      ENDDO
      VOIGT=1.128379*VV
      RETURN
112   Y2=Y*Y
      IF (Y.LT.11.-.6875*X) GO TO 113
      
      U=X-XX(3)
      V=X+XX(3)
      VOIGT=Y*(HH(3)/(Y2+U*U)+HH(3)/(Y2+V*V))
      RETURN
      
113   U=X-XX(1)
      V=X+XX(1)
      UU=X-XX(2)
      VV=X+XX(2)
      VOIGT=Y*(HH(1)/(Y2+U*U)+HH(1)/(Y2+V*V)+HH(2)/(Y2+UU*UU)+HH(2)/(Y2+
     1VV*VV))
      RETURN
      END

*******************************************************
      INTEGER FUNCTION LANG(A)
      
      CHARACTER*1 A
      
      SELECT CASE (A)
        CASE ('s','S')
          LANG = 0
        CASE ('p','P')
          LANG = 1
        CASE ('d','D')
          LANG = 2
        CASE ('f','F')
          LANG = 3
        CASE ('g','G')
          LANG = 4
        CASE ('h','H')
          LANG = 5
        CASE ('i','I')
          LANG = 6
        CASE ('k','K')
          LANG = 7
        CASE ('l','L')
          LANG = 8
        CASE ('m','M')
          LANG = 9
        CASE ('n','N')
          LANG = 10
        CASE ('o','O')
          LANG = 11
        CASE ('q','Q')
          LANG = 12
        CASE ('r','R')
          LANG = 13
        CASE ('t','T')
          LANG = 14
        CASE ('u','U')
          LANG = 15
        CASE ('v','V')
          LANG = 16
        CASE ('w','W')
          LANG = 17
        CASE ('x','X')
          LANG = 18
        CASE ('y','Y')
          LANG = 19
        CASE ('z','Z')
          LANG = 20
      END SELECT
      
      RETURN
      END


*******************************************************
***   integration upper limit calculation
      REAL*8 FUNCTION UPPLIM(UIL,T)
      IMPLICIT REAL*8(A-H,O-Z)

c        UPPLIM = 5.D0*(UIL+T)
      IF (UIL.GT.T) THEN
        UPPLIM = 3.D0*UIL+2.D0*T
      ELSE
        UPPLIM = T*5.D0
      ENDIF

      RETURN
      END

*******************************************************
*** ratio POP(nl)/POP(n) for high-n states
*** fit from simulation with Ne = 1.D0
*
* this is used to simulated l-distribution within a specific n
* which is more coronal rather than statistical
*
*******************************************************
      REAL*8 FUNCTION PNLPN(N,L)
      IMPLICIT REAL*8(A-H,O-Z)

*** real from integer
      AN = N
      AL = L
      AL2 = AL*AL

*** old stuff is commented
c      A = 0.03646D0/(0.624D0-1.D0/AN**0.705D0)
c      C = 14.12D0/(DSQRT(AN) - 1.54D0)
c      D = 0.041415*AN**0.5712D0

c      B = DLOG(A/0.202)+0.025*AN*AN
c      B = B/(AN-1.D0)**C
      
c      PNLPN = A * DEXP(-B*AL**C) * (AL + 0.5D0)/(AL + D)

      A = 0.06444D0 + 0.3238D0/AN**1.1895D0
      C = 3.006D0 + 333.8D0/AN**1.7313D0
      D = 0.1478D0*AN**0.5012D0 - 0.1514D0
      
      B = (0.036889D0*AN**1.88268D0 - DLOG(0.299673/A))
     *     / (AN - 1.D0)**C
      
      PNLPN = A * DEXP(-B*AL**C) * (AL2 + 1.D0)/(AL2 + D)

      RETURN
      END

      REAL*8 FUNCTION TPNLPN(N)
      IMPLICIT REAL*8(A-H,O-Z)
      
      TPNLPN = 0.D0
      DO L = 0,N-1
        TPNLPN = TPNLPN + PNLPN(N,L)
      ENDDO
      
      RETURN
      END


*******************************************************
* total Einstein coefficient from nl
* only works for H-like
*******************************************************
      REAL*8 FUNCTION ANL(N,L,ZI)
      IMPLICIT REAL*8(A-H,O-Z)
      INTEGER ZI

      AN = N
      AL = L
      GNL = 2.D0*(2.D0*AL+1.D0)
      ANL = 0.D0
      
      DO NLOW = 1,N-1
      
        F1 = 0.D0
        F2 = 0.D0
        
        DE = ZI*ZI*13.6057*(1.D0/NLOW/NLOW - 1.D0/AN/AN)
        
        IF (L.GT.0.AND.L.LT.NLOW+1) F1 = FNLNL(N,L,NLOW,L-1,DE,ZI)
        IF (L.LE.N-1.AND.L.LT.NLOW-1) F2 = FNLNL(N,L,NLOW,L+1,DE,ZI)
        
        ANL = ANL + 4.34D7*DE*DE/GNL*2.D0*
     *            ((2.D0*(AL-1.D0)+1.D0)*F1 + 
     *             (2.D0*(AL+1.D0)+1.D0)*F2 )
      
      ENDDO

      RETURN
      END

*******************************************************
*** energy difference between nl1 and nl2 in hydrogen-like ions
*** order of l's is not important
*******************************************************

      FUNCTION DENLL(N, L1, L2, ZI)
      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER ZI

      RY =13.6057D0
      ALPHA = 0.00729927D0
      
      
      LI = L1
      J1 = LI + 0.5D0
      J2 = LI - 0.5D0
      GJ1 = 2.D0*J1 + 1
      GJ2 = 2.D0*J2 + 1
      DE1 = 4.D0*N/(J1+0.5D0) - 3
      DE2 = 4.D0*N/(J2+0.5D0) - 3

      IF (LI .EQ. 0) THEN
        DENLI = DE1
      ELSE
        DENLI = ( GJ1 *DE1 + GJ2*DE2 )/ (GJ1+GJ2)
      END IF

      DENL1 = DENLI
      LI = L2
      J1 = LI + 0.5D0
      J2 = LI - 0.5D0
      GJ1 = 2.D0*J1 + 1
      GJ2 = 2.D0*J2 + 1
      DE1 = 4.D0*N/(J1+0.5D0) - 3
      DE2 = 4.D0*N/(J2+0.5D0) - 3
      IF (LI .EQ. 0) THEN
        DENLI = DE1
      ELSE
        DENLI = ( GJ1 *DE1 + GJ2*DE2 )/ (GJ1+GJ2)
      END IF
      DENL2 = DENLI

      DENLL = DABS(-0.25D0*ALPHA*ALPHA*RY*(ZI**4)/(N**4)*(DENL2-DENL1)) !IN EV

      RETURN
      END

*******************************************************
*** exponential integral E1(X) ***
*******************************************************

      FUNCTION E1INT(X)
      IMPLICIT REAL*8 (A-H,O-Z)
      
      E1INT = DEXP(-X) * 
     *        DLOG(1.D0 + 1.D0/X - (1.D0/X - DLOG(1.D0 + 1.D0/X)) *
     *        (X**2 + 4.054D0*X + 2.72202D0) /
     *        (X**2 + 5.72067D0*X + (1.D0 + 0.5032*X/(1.D0+29.3D0*X)**2)
     *       *6.207D0))
     
      
      RETURN
      END

*******************************************************
*** van Regemorter rate from Salzmann's book      
*******************************************************

      FUNCTION VREGRA(TEV,DELE,CIC)
      IMPLICIT REAL*8 (A-H,O-Z)
      
      RY = 13.6057D0
      Y = DELE/TEV
            
      VREGRA = 3.2D-7*(RY/TEV)**1.5D0*DABS(CIC)*DEXP(-Y)/Y*
     *         0.2757D0*E1INT(Y)  ! 0.2757 = DSQRT(3)/2/PI
      
      RETURN
      END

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

********************************************************************
*** Einstein coefficient when the upper is nl
********************************************************************

      FUNCTION ARADNL(DELE,CIC,GLOW,L)
      IMPLICIT REAL*8 (A-H,O-Z)
      
      REAL*4 GLOW
      ARADNL = 4.34D7*DELE*DELE*GLOW*DABS(CIC)/2.D0/(2.D0*L+1.D0)
      
      RETURN
      END

********************************************************************
*** Random number seed
********************************************************************

      SUBROUTINE R_SEED(N)
      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER SEED,CLOCK
      CHARACTER ERRMSG*100
      
      ALLOCATABLE SEED(:)
      
      CALL RANDOM_SEED(size = n)
      ALLOCATE(SEED(N),STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHALL('SEED',IFLAG,ERRMSG)
      
      CALL SYSTEM_CLOCK(COUNT=CLOCK)
      seed = clock + 37 * (/ (i - 1, i = 1, n) /)
      CALL RANDOM_SEED(PUT = seed)
      
      DEALLOCATE(SEED,STAT=IFLAG,ERRMSG=ERRMSG)
        CALL CHDALL('SEED',IFLAG,ERRMSG)
      
      RETURN
      END
****************************************
      REAL*8 FUNCTION RANDFU(A,ZI)
      REAL*8 R(5,5),A,RANDNR
      INTEGER ZI
      EXTERNAL RANDNR
      
c      CALL RANDOM_NUMBER(R)
      
*** +- 20%
c      RANDFU = 1.D0 + (0.5D0 - R(1,1))/2.5D0
*** +- 30%
c      RANDFU = 1.D0 + (0.5D0 - R(1,1))*0.6D0
*** factor of 10 (but careful: it's on a log scale)
c      RANDFU = 10.D0**((0.5D0 - R(1,1))*2.D0)
c      print*,randfu
c      IF (K.EQ.1) THEN
c         RANDFU = 1.D0
c      ELSE


        RANDFU = RANDNR(A)
c        IF(ZI.NE.4) RANDFU = 1.D0

c      ENDIF
      
      
      RETURN
      END

c --- normal distribution ---
      REAL*8 FUNCTION RANDNR(A)
      
      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER ZI
      COMMON /Z/ COKRA,RY,PI,EI,ZI
      REAL*8 R(5,5),A,R1,R2,S,z0,make_random
      EXTERNAL make_random
      
      SQLN2  = 0.832554611D0
      do while (.true.)
      
        CALL RANDOM_NUMBER(R)
        
        r1 = 2.d0*make_random(r(1,1))-1.d0
        CALL RANDOM_NUMBER(R)
        r2 = 2.d0*make_random(r(1,1))-1.d0
        s = r1**2 + r2**2
      
        if (s.eq.0.d0.or.s.gt.1.d0) cycle
        
        ! DW is the HWHM width divided by SQLN2

c        DW = 0.361573873D0      ! factor of 2
        DW = 1.201122409D0      ! factor of 10
        z0 = r1*DW*dsqrt(-dlog(s)/s)
        
        RANDNR = 10.D0**z0
        exit
        
      ENDDO

      RETURN
      END

      REAL*8 FUNCTION make_random(a)
      REAL*8 a
      INTEGER*8 i
      
      i = a * 1d10
      make_random = dabs(a * 1d10 - i)
      
      RETURN
      END

*****************************************************

**** allocatable array messages

      SUBROUTINE CHALL(ANAME,IFLAG,ERRMSG)
      
      INCLUDE 'param.inc'

      CHARACTER*(*) ANAME
      CHARACTER ERRMSG*100
      INTEGER IFLAG

      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG

      
      
      IF (IFLAG.EQ.0) THEN
        IF (NDEBUG.EQ.6)
     *        PRINT*,' +++   Array ',ANAME,' allocated successfully'
      ELSE
        PRINT*," ------------------- "
        PRINT*," --- Couldn't allocate ",ANAME,': ',IFLAG
        PRINT*," --- ",ERRMSG
        PRINT*," ------------------- "
        STOP
      ENDIF
      
      RETURN
      END

* ---- *

      SUBROUTINE CHDALL(ANAME,IFLAG,ERRMSG)
      
      INCLUDE 'param.inc'

      CHARACTER*(*) ANAME
      CHARACTER ERRMSG*100
      INTEGER IFLAG
      
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG

      IF (IFLAG.EQ.0) THEN
        IF (NDEBUG.EQ.6)
     *        PRINT*,' $$$   Array ',ANAME,' deallocated successfully'
      ELSE
        PRINT*," ------------------- "
        PRINT*," --- Couldn't deallocate ",ANAME,': ',IFLAG
        PRINT*," --- ",ERRMSG
        PRINT*," ------------------- "
        STOP
      ENDIF
      
      RETURN
      END

******************************************

      SUBROUTINE DO_TIME(TEXT,IKEY)
      CHARACTER*(*) TEXT
      REAL*4 TIME
      INTEGER ITIM(3),IKEY
      
      CALL CPU_TIME(TIME)
c      CALL ITIME(ITIM)
      
      PRINT '(A,A,F16.2,A)',TEXT,": ",TIME," seconds"
      IF (IKEY.EQ.1) 
     *   WRITE (12,'(A,A,F16.2,A)') TEXT,": ",TIME," seconds"

      
      RETURN
      END

******************************************

      INTEGER*8 FUNCTION NIDX(NLONG,NU,NL)
      INTEGER*8 NLONG,NU,NL
      
c *** used to reduce dimension of PRAD      
      
      NIDX = (NL-1)*NLONG - NL*(NL-1)/2 + NU-NL
      
      RETURN
      END

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

*** calculate ion populations

      SUBROUTINE POPION(NSPMIN,NSPMAX,NTOTRM,POPT,POP)
      IMPLICIT REAL*8 (A-H,O-Z)
      
      INCLUDE 'param.inc'
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS),
     *  POPT(NIMIN:NIMAX),POP(NDIM),NTOTRM(NIMIN:NIMAX)
      COMMON /DMTRM/NM1,NM2,NMT
      
      DO L1 = NSPMIN,NSPMAX
        POPT(L1) = 0.D0
        DO L2 = 1,NTOTRM(L1)
          POPT(L1) = POPT(L1) + POP(NMT(L1,L2))
        ENDDO
      ENDDO
      
      RETURN
      END SUBROUTINE POPION

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

***   final output of ionization distribution

      SUBROUTINE FCSD(NSPMIN,NSPMAX,POPT,TEV,EDEN)
      INCLUDE 'param.inc'
      INTEGER JY
      REAL*8 POPT(NIMIN:NIMAX),TEV,EDEN
      
      OPEN (23,FILE='finalcsd.dat')
      WRITE (23,'(2(A,1PE11.5))') '# Zsp      Pop         Te = ',
     *   TEV,'  Ne = ',EDEN
      DO JY = NSPMIN,NSPMAX
        WRITE (23,'(I5,1PE18.8)') JY,POPT(JY)
      ENDDO
      CLOSE (23,STATUS='KEEP')
      
      RETURN
      END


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

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

*** Output for a given time      

      SUBROUTINE TIMEPR(TEND,NDIM1,POP,POPST,POPLTE,POPCE)
      
      IMPLICIT REAL*8 (A-H,O-Z)
      CHARACTER FNAME*18

      INCLUDE 'param.inc'

      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS),
     *  POPST(NDIM),POP(NDIM),POPLTE(NIMIN:NIMAX,NTRMS),
     *  POPCE(NIMIN:NIMAX,NTRMS)
      COMMON /DMTRM/NM1,NM2,NMT
      
        WRITE (FNAME,'(1PE14.8,".dat")') TEND
        OPEN  (27,FILE=FNAME)
        WRITE (27,'("# No.",2X,"Z/No    ",5X,"Pop",9X,"LTE",7X,"Pop/LTE",
     *    6X,"Corona",5X," CRE  ")')
        DO KIT=1,NDIM1
          WRITE(27,'(I4,2X,I2,"/",I5.5,8(1X,1PE11.3E3))')
     *     KIT,NM1(KIT),NM2(KIT),POP(KIT),POPLTE(NM1(KIT),NM2(KIT)),
     *     POP(KIT)/POPLTE(NM1(KIT),NM2(KIT)),POPCE(NM1(KIT),NM2(KIT)),
     *     POPST(KIT)
        ENDDO
        CLOSE (27)

      RETURN
      END SUBROUTINE TIMEPR

*******************************************************
****************   COMMENTS      **********************

*  the variable names ending with 0 denote the original values,
*  and the same names without 0 denote new dynamic values



*   ADEN: ion density
*  AMASS: atomic mass of the element
*   AMAT: rate matrix
*     BC: beam center
*    BFW: beam FWHM
*   BLOW: lower edge of a beam
*     BP: beam part
*   BUPP: upper edge of a beam
*     CI: oscillator strengths
*  CI3BI: constant for ionization calculations
*  CI3BR: constant for ionization calculations
*    CIC: current oscillator strength
* COLEAV: collisional depopulation rate
* COMCOE: constant for excitation calculations
*COMCOG1: constant for gaussian beam (norm.const)
*COMCOG2: constant for gaussian beam (exp. const)
*CONSTMI: constant for multiple ionization calculations
*   DEGN: statistical weights
*   DEIT: ionization potential lowering
*   DELE: current energy difference between two states
*   EDCN: external electron density
*   EDEN: total electron density
* EFFRAD: ratio plasma_length_in_direction_of_view/smallest_radius
* EFFTMP: ratio Ti/Te (in escape & line profile)
*    EI1: current ionization potential (AGGR)
*   ENRG: energies from the ground state
*  ENRG1: energies from the current ionization potential
* FDEVSS: number of spectrum points
*  FNAME: file name(s)
*  GAMMA: Doppler width
* GAMMAN: natural width
* GAMINS: instrumental width
*  HMASS: reduced mass for heavy-particle excitation
* ISPCTR: number of spectrum points
*    KSI: number of equivalent electrons
*   KSIN: number of equivalent electrons in the sub-outer shell
* LOGTDP: true if a problem is time-dependent
*   LOPT: value of l for optical electron; only used for proton collisions
*  NATRM: number of autoionizating states within an ion
* NATRMS: maximal allowed number of autoionizating states within an ion
* NELMAX: spectroscopic charge of the maximal ion having electrons
* NEXTIN: maximal number of CX transitions
* NEXTRN: actual number of CX transitions
*  NDDEP: time-dependence of parameters
*   NDIM: maximal number of states
*  NDIM1: current total number of states
* NFILEV: number of the output unit for a particular state
* NHIGHN: number of H-like high-n levels
* NLASTR: actual number of laser transitions
*    NM1: returns ion charge for a state from the total list 
*    NM2: returns ion state number for a state from the total list
*    NMT: returns state number in total list from ion charge and ion state number
* NOSPCT: no spectrum files if negative
*  NNION: number of state in its ion which is the ionization limit for an 
*         autoionizing state
* NNTRMS: number of non-autoionizating states (below first ioniz.pot.) within 
*         an ion
*    NPI: maximal number of steps in PARAM.INP
*NPOINTS: ISPCTR
* NSPMIN: minimal spectroscopic charge
* NSPMAX: maximal spectroscopic charge
* NTOTRM: number of all states within an ion
*   NTRM: number of non-autoionizing states within an ion
*  NUCCH: nuclear charge
* PLANCK: grey body coefficient (radiance/Planck)
*    POP: state populations
*   PRAD: radiative probabilities
* PROBEX: electron impact excitation probabilities
* PROBDX: electron impact de-excitation probabilities ----------- not anymore
*  PROBI: ionization probabilities
* PROBRR: radiative recombination probabilities
*    PT2: fraction of second Maxwellian
*   QNMB: quantum numbers (string)
*   SPIZ: photoionization cross section
*   SMGR: recombination cross section
*   TAU0: optical depth at the line center
* TEMPLN: Planck temperature
*   TEND: end time of a time step
*    TEV: electron temperature of the bulk plasma
*  TEV32: TEV**1.5
*     TC: current temperature (either bulk or 2nd)
*   TC32: TC**1.5
*   TINI: start time
* TIMEND: final time of a run
*    VEL: electron velocity
*    UIL: energy difference (for ioniz/recomb)
* UPPLIM: upper limit of finite integral in rate calculations
*     WL: transition wavelength
*  ZMEAN: mean charge
* Z2MEAN: mean charge squared
*  Z2ION: sum(Z^2*ionpop)
*  ZPROJ: projectile charge for heavy-particle excitation
