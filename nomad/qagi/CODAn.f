***********************************************************
*                        N O M A D                       /*
*               Collisional-Radiative Code               /*
*                   Plasma Laboratory                    /*
*               Weizmann Institute of Science            /*
*                    Rehovot, Israel                     /*
* Yuri V. Ralchenko, V.A.Bernshtam, V.Fisher, Y.Maron    /*
*                    1993-..                             /*
*                                                        /*
*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*/*

* This version was compiled with
* maximal number of ion stages: NION                  37
* maximal number of ion levels below 1st IP: NNTRMS   99  <- very severe condition
* maximal number of ion autoionizing levels: NATRMS   35
* maximal total number of levels in all ions:         NDIM
*
***********************************************************


      PROGRAM NOMAD

**** calls the main subroutine QUASI

      IMPLICIT REAL*8 (A-H,O-Z)
      CHARACTER FNAME*9,FNINQ*7,QNMB*13,QNMB0*13,QNMBTM*13,ELEM*2,ANSW
      LOGICAL*4 LEXIST
      LOGICAL LASER
      REAL SECOND

      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     *           NDIM=600,NPI=1000,NDIM4=NDIM*4,NEXTIN=10)

      DIMENSION NTRM(NION),NM1(NDIM),NM2(NDIM),NMT(NION,NTRMS),
     * NI(NION,NTRMS),NTRM0(NION),NATRM(NION),NTOTRM(NION)
      DIMENSION ENRG0(NION,NTRMS),QNMB0(NION,NTRMS),DEGN0(NION,NTRMS)
     * ,CI0(NION,NTRMS,NTRMS),KSI0(NION,NTRMS),KSIN0(NION,NTRMS)
     * ,BSMP0(NION,NTRMS,NTRMS,4),XCF0(NION,NTRMS,NTRMS,7)
     * ,ITPR0(NION,NTRMS),NI0(NION,NTRMS)

      COMMON /DATA0/ ENRG0,BSMP0,XCF0,DEGN0,CI0,KSI0,KSIN0,ITPR0
     *              ,NI0,QNMB0
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /DMNSN/NDIM1
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /TDPAR/ TEA,TEB,TEC,DENA,DENB,DENC,DEND,EDENA,EDENB,EDENC
     * ,EDEND,BCA,BCB,BCC,BPA,BPB,BPC,BFWA,BFWB,BFWC
     * ,TEV2A,TEV2B,TEV2C,PT2A,PT2B,PT2C
      COMMON /NZ/ NUCCH,NZ(NION),NMIN(NION)
      COMMON /NAG/NAGGROUT,NAGNAG(NION)
      COMMON /NINP/TINI,DT,NAGGOUT,ndt,NCROSS,NDDEP,NDIREC,NMNPP,NOPAC
     * ,NSPECT,NEED
      COMMON /SCALE/ DSCL,SCL /SOURCE/ SRCAMP,TIMEND,ISOURC,ISRCLV
      COMMON /PROUT/ ITPR(NION,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /PI/ PION(NION),QNMB(NION,NTRMS)
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /EXTDEP/ TIMEDP(NPI),TEMPDP(NPI),DENIDP(NPI),DENEDP(NPI)
     *  ,PCBEAM(NPI),CNBEAM(NPI),FWBEAM(NPI),RADIDP(NPI)
      COMMON /EFFTMP/EFFTMP,EFFRAD,GAMINS,NOSPCT,IPROWD,NEXCL,ILNSPL
      COMMON /MAINQU/ NFILEV(NION,NTRMS)
      COMMON /ELEM/ ELEM
       COMMON /EXTINP/ EXTINP(NEXTIN,5), ALASER(NEXTIN,0:8), NEXTRN, 
     *    NLASTR, LASER

        SECOND = 0.0
        SECOND = SECNDS(SECOND)
*****************************************************************
        PRINT *,"******************************"
        PRINT *,"* Collisional-Radiative Code *"
        PRINT *,"*         N O M A D          *"
        PRINT *,"*   WIS Plasma Laboratory    *"
        PRINT *,"******************************"

**** INQUIRING INPUT FILES 'IN*.INP' ****************************
**** ALL INPUT FILE NAMES ARE COMPOSED OF CAPITALS **************
**** AND HAVE EXTENSION '.INP' **********************************

      INQ=0
100   INQ=INQ+1
      WRITE (FNINQ,'(2HIN,I1,".INP")') INQ
      INQUIRE (FILE=FNINQ,EXIST=LEXIST)  
      IF (.NOT.LEXIST) THEN 
        PRINT *,"ERROR: file IN1.INP not found"
        GOTO 90
      ENDIF

**** READING BASIC INPUT INFORMATION ****
      CALL READIN(FNINQ)

c      SMX=1.D-10    !<------------- max cross section (second)
      NTRM=NTRM0

**** ALL OUTPUT FILE NAMES ARE COMPOSED OF lower case letters ****
**** AND HAVE EXTENSION '.dat'                                ****

        IF (NSPECT.GT.0) THEN 
          OPEN (26,FILE='intint.dat')
          WRITE (26,'(A,$)') '      Time      '
        ENDIF

        OPEN (11,FILE='total.dat')
        OPEN (12,FILE='inform.dat')
        OPEN (13,FILE='groundpp.dat')
        OPEN (14,FILE='iontotpp.dat')
        OPEN (15,FILE='param.dat')
        OPEN (17,FILE='levelspd.dat')
        OPEN (18,FILE='levelspp.dat')
        OPEN (23,FILE='losses.dat')

        WRITE (15,'(5X,"Time",13X,"TeV",6X,"Iden",9X,"Eden",9X,"Z",6X,
     *    "StDev",6X,"Radius",6X,"RadLosses",4X,"EleLosses",5X,
     *      "RRLosses",5X,"BCen/T2",6X,"BFWidth",6X,"BT2Part")')
        WRITE (14,'(a,100(5X,A2,A1,I2.2,6X))') "    Time       ",
     *    (ELEM,'_',NP1, NP1=NSPMIN,NSPMAX)
        WRITE (23,'(a,100(2(5X,A3,I2.2,6X)))') "    Time       ",
     *    ('el_',NP1,'rl_',NP1, NP1=NSPMIN,NSPMAX)
        WRITE (13,'(a,100(4X,A2,A2,A1,I2.2,5X))') "    Time       ",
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

        IF (NCROSS.EQ.2.OR.NCROSS.EQ.3) THEN
          PRINT '(a,$)', '   Initial COMPOSITION: '
          IF (NCROSS.EQ.2) PRINT *,'CRE'
          IF (NCROSS.EQ.3) PRINT *,'LTE'
          PRINT *
        ENDIF

       IF (NDEBUG.EQ.1) OPEN (3,FILE='debug')
       IF (NDDEP.GE.2) 
     *  PRINT '(/,'' ** T(t) and N(t) taken from file PARAM.INP **'',/)'


**** SCREEN + 'inform.dat' OUTPUT ****************************************

      IF (NOPAC.NE.0) THEN 
        PRINT '(a,1PE9.2,a,1PE9.2,a,/)',
     *   ' Opacity INCLUDED:      RADIUS = ',RADIUS*10,' mm, LENGTH = ',
     *   RADIUS*10*EFFRAD,' mm'
      ENDIF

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

      PRINT 15, TEV,ADEN,EDEN,ndt,dt,TINI,TIMEND,SCL
      WRITE (12,15) TEV,ADEN,EDEN,ndt,dt,TINI,TIMEND,SCL

      IF (EFFTMP .GT. 1.D-10) PRINT '(a,f5.1)','  EFFTMP =',EFFTMP
      IF (DABS(EFFRAD) .GT. 1.D-10) PRINT'(a,f5.1)' ,'  EFFRAD =',EFFRAD

      IF (NSPECT.NE.0.AND.IPROWD .NE. 0) 
     *   PRINT*,'  Profile width: ',IPROWD,' * GAMMAs'

      IF (LASER) THEN
        DO KLA = 1,NLASTR
          IF (ALASER(KLA,1).EQ.0.D0) EXIT
          PRINT '(a,F4.0,F4.0,a,F4.0,E10.3)',
     *      ' Laser Pumping added for ',
     *      ALASER(KLA,1),ALASER(KLA,2),
     *      ' -> ',ALASER(KLA,3),ALASER(KLA,4)
        ENDDO
      ENDIF

      IF (PT2 .GT. 1.D-10) THEN
        PRINT 25, TEV2,PT2
        WRITE (12,25) TEV2,PT2
      ENDIF

      IF (BP .GT. 1.D-10) THEN
        PRINT 26, BC,BFW,BP
        WRITE (12,26) BC,BFW,BP
      ENDIF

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

      END SELECT

15    FORMAT (' Temp = ',F7.1,' eV *** Ion dens = ',1P,D8.1,' cm-3',
     * ' *** Electron dens (const) = ',1PD8.1,' cm-3',/,
     * 1x,i4,' steps of ',1pd8.1,' sec from ',1PD14.7,' to',
     * 1PD14.7,' sec',/,' Input SCALE FACTOR: ',1PD6.0)
25    FORMAT (' Second T2 = ',F8.1,' eV of ',1PE10.3)
26    FORMAT (' Beam at ',F7.0,' eV (FW =',F7.1,' eV) of',1PE10.3)

40    NAGGROUT=0
      ADEN = DENI

      CALL TOTDIM(NSPMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT)
      PRINT '('' CURRENT Total Number of States ='',I4)',NDIM1

**** header for levelspd.dat and levelspp.dat ****

      WRITE (17,177) "       Time   "
      WRITE (18,177) "       Time   "
177   FORMAT(A,$)

      NSTART = 30

      DO K1 = NSPMIN,NSPMAX
        DO K2 = 1,NTRMS
          IF (ITPR(K1,K2).EQ.0) CYCLE
          NSTART = NSTART + 1
          NFILEV(K1,K2) = NSTART
          WRITE(FNAME,9999) K1,K2,'.dat'

          QNMBTM = QNMB0(K1,K2)
          IF (K1.EQ.NUCCH+1) QNMBTM = '_Nucleus_____'

          DO KQ = 1,13
            IF (QNMBTM(KQ:KQ) .EQ. ' ') QNMBTM(KQ:KQ) = '_'
          ENDDO
          WRITE (17,'(3x,A13,$)') QNMBTM
          WRITE (18,'(3x,A13,$)') QNMBTM

          OPEN(NSTART,FILE=FNAME)

          WRITE (NSTART,'(1x,A13,9X,''POP'',9X,''  POP/CRE '',
     *     7X,''POP/Ion'',7X,'' POP*Ni/Dgn'',
     *     5X,''POP/Ion/Dgn'',7X,''Corona'',
     *     12X,''LTE'',12X,''CRE'',11X,''ELos         '',$)') QNMBTM
          IF (K1.EQ.NUCCH+1) WRITE(NSTART,*) ' '

        ENDDO
      ENDDO

      WRITE (17,'(2x)')
      WRITE (18,'(2x)')

**** call the main subroutine ****
      CALL QUASI

      IF(NAGGROUT.NE.1) GOTO 100

      DO K1 = NSPMIN,NSPMAX
        DO K2 = 1,NTRMS
          IF (ITPR(K1,K2).GT.0) CLOSE(NFILEV(K1,K2),STATUS='DELETE')
        ENDDO
      ENDDO
      GOTO 40

90    CONTINUE

      PRINT *,'Run Time: ',SECNDS(SECOND),' sec'

      STOP 'Bye...'

9999  FORMAT (I2.2,I3.3,A4)

      END

***********************************************************************

      BLOCK DATA VERNER

      IMPLICIT REAL*8 (A-H,O-Z)
      COMMON /RRCS/RXX(11),PH(6,0:5,5),NHYD

**** Fits of H-like(n,l)  photoionization cross section ****
**** Dmitri Verner (unpublished)                        ****

      DATA (PH(1,0,J),J=1,5) 
     */0.310083D+00,0.558918D+01,0.100091D+02,0.221666D+00,0.374855D+02/
      DATA (PH(2,0,J),J=1,5)
     */0.593824D+00,0.829355D+01,0.152584D+01,0.809659D+00,0.618600D+02/
      DATA (PH(2,1,J),J=1,5)
     */0.508621D+00,0.880084D+01,0.146499D+01,0.905961D+00,0.208688D+03/
      DATA (PH(3,0,J),J=1,5)
     */0.144201D+01,0.783974D+01,0.999711D+00,0.113482D+01,0.140062D+02/
      DATA (PH(3,1,J),J=1,5)
     */0.977016D+00,0.956290D+01,0.115953D+01,0.597521D+00,0.149590D+03/
      DATA (PH(3,2,J),J=1,5)
     */0.966466D+00,0.969138D+01,0.711086D+00,0.789130D+00,0.108352D+03/
      DATA (PH(4,0,J),J=1,5)
     */0.347304D+01,0.680734D+01,0.659824D+00,0.106487D+01,0.205008D+01/
      DATA (PH(4,1,J),J=1,5)
     */0.136389D+01,0.108906D+02,0.686074D+00,0.141867D+01,0.198401D+03/
      DATA (PH(4,2,J),J=1,5)
     */0.150404D+01,0.102463D+02,0.556238D+00,0.246669D+00,0.135142D+03/
      DATA (PH(4,3,J),J=1,5)
     */0.156119D+01,0.100616D+02,0.491298D+00,0.186547D+00,0.376125D+02/
      DATA (PH(5,0,J),J=1,5)
     */0.520672D+01,0.703375D+01,0.567848D+00,0.133863D+01,0.122006D+01/
      DATA (PH(5,1,J),J=1,5)
     */0.202063D+01,0.112879D+02,0.593798D+00,0.182635D+01,0.132913D+03/
      DATA (PH(5,2,J),J=1,5)
     */0.155246D+01,0.126194D+02,0.391061D+00,0.134681D+01,0.776563D+03/
      DATA (PH(5,3,J),J=1,5)
     */0.157846D+01,0.125119D+02,0.374741D+00,0.314789D+00,0.547265D+03/
      DATA (PH(5,4,J),J=1,5)
     */0.158781D+01,0.124764D+02,0.355552D+00,0.301637D+00,0.142157D+03/
      DATA (PH(6,0,J),J=1,5)
     */0.881575D+01,0.655671D+01,0.445000D+00,0.128401D+01,0.403029D+00/
      DATA (PH(6,1,J),J=1,5)
     */0.318906D+01,0.108991D+02,0.482297D+00,0.189652D+01,0.519735D+02/
      DATA (PH(6,2,J),J=1,5)
     */0.178403D+01,0.141752D+02,0.443390D+00,0.208515D+01,0.166984D+04/
      DATA (PH(6,3,J),J=1,5)
     */0.159640D+01,0.149353D+02,0.291857D+00,0.143676D+01,0.395564D+04/
      DATA (PH(6,4,J),J=1,5)
     */0.143683D+01,0.157777D+02,0.296945D+00,0.828003D+00,0.520140D+04/
      DATA (PH(6,5,J),J=1,5)
     */0.144020D+01,0.157610D+02,0.289018D+00,0.824330D+00,0.126182D+04/

      END

**********************************************************************

      FUNCTION SVFI3B(U)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This function calculates sigma*v for ionization or
****    3-body recombination for consequent averaging over
****    electron energy distribution
**** input: U - energy
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)

      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     *           NDIM=600,NPI=1000,NDIM4=NDIM*4)
      INTEGER ZI
      CHARACTER QNMB*13,LO*1

      DIMENSION ENRG1(NION,NTRMS)
      DIMENSION DEGN(NION,NTRMS),CI(NION,NTRMS,NTRMS),ENRG(NION,NTRMS)

      COMMON /R/ ENRG1,ENRG,DEGN,CI
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
      COMMON /Z/RY,EI,ZI
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /IX/ TC,TC32,IX
      COMMON /IONCOM/ CI3BI,CI3BR
      COMMON /COMCOE/ COMCOE,CKRAM
      COMMON /PI/ PION(NION),QNMB(NION,NTRMS)

      X = U/UIL + IX
c      SGM=6.51D-14/UIL/UIL/X*AA*DLOG(X)/(1.D0+BB/X/X+CC/X)
      TMP1 = DLOG(X)/X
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
      IF (IBP.EQ.1) SVFI3B = SGM*5.93D7*DSQRT(U)*BHT
      IF (IX.EQ.0.AND.U.LT.UIL) SVFI3B = 0.D0

      IF(SVFI3B.LT.0.D0) THEN
        PRINT  '(''SVFI3B IS NEGATIVE for '',3i4)', zi, il, iu
        STOP 'ERROR in SVFI3B'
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
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     *           NDIM=600,NPI=1000,NDIM4=NDIM*4)
      INTEGER ZI
      CHARACTER QNMB*13

      DIMENSION NTRM(NION),NI(NION,NTRMS),NTRM0(NION),NATRM(NION)
     * ,NTOTRM(NION)
      DIMENSION DEGN(NION,NTRMS),CI(NION,NTRMS,NTRMS),ENRG(NION,NTRMS),
     * ENRG1(NION,NTRMS)

      COMMON /NZ/ NUCCH,NZ(NION),NMIN(NION)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /R/ ENRG1,ENRG,DEGN,CI
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /RRCS/ R(11),PH(6,0:5,5),NHYD
      COMMON /Z/RY,EI,ZI
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /LAGGR/ LAGGR(NION),NCONTL
      COMMON /IX/TC,TC32,IX
      COMMON /PI/ PION(NION),QNMB(NION,NTRMS)
      COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
      COMMON /COMCOE/ COMCOE,CKRAM

            
c      ANI=NI(ZI,IL)+1-NI(ZI,1)     !<----- shifting principal quantum number
c      ANI2=ANI*ANI
c      AZI2=ZI*ZI
c      RAT=DEGN(ZI,IL)/ANI2/LAGGR(ZI)
c      SGMR=2.1D-22*RY*RY*AZI2*AZI2*RAT/U/(U+EI)/ANI2/ANI
      
      NXN=R(1)+.1D0
      NN =R(3)+.1D0

      SELECT CASE(NXN)
        CASE (-1)   ! Kramers from Sobelman Eq. (9.266)
         SPIZ = 7.91D-18/ZI/ZI*((EI+U)/U)**3*NI(ZI,IL)

        CASE (1)   ! D.A.Verner et al, ApJ, 465, 487 (1996)
         SPIZ = 1.D-18*R(3)
         X    = (U + EI)/R(2) - R(7)
         Y    = DSQRT(X*X + R(8)*R(8))
         YYA  = DSQRT(Y/R(4))
         Q    = 0.5*R(5) - 5.5 - R(9)
         FY   = ((X - 1)*(X - 1) + R(6)*R(6))
         FY   = FY*Y**Q/(1.D0 + YYA)**R(5)
         SPIZ = SPIZ*FY

        CASE (2)   ! R.E.H.Clark et al, ADNDT, 1986
         X    = (U + EI)/EI
         CF1  = NUCCH + R(4) + R(5)/NUCCH
         CF1  = CF1*CF1
         CF2  = NUCCH + R(6) + R(7)/NUCCH
         CF2  = CF2*CF2
         SPIZ = 0.D0

         DO K=1,NN
           SPIZ = SPIZ + R(7+K)*X**(R(2) + K - 1)/CF1
         ENDDO
         DO K=NN+1,4
           SPIZ = SPIZ + R(7+K)*X**(R(2) + K - 1)/CF2
         ENDDO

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
         SPIZ = (R(2) + R(3)/X + R(4)/X/X) * X**(-3.5-R(5)) * BS

      END SELECT

30    IF (IX.EQ.-1) THEN
        SVFRR = SPIZ
        RETURN
      ENDIF

	SGMR = DEGN(ZI,IL)/DEGN(ZI+1,1)*(U + EI)*(U + EI)/U/1.02D6*SPIZ
      IF(SGMR.GT.SMX) SGMR=SMX
      VEL = 5.93D7*DSQRT(U)
      EED = 1.9028317D-8*VEL
      EED = EED*DEXP(-U/TC)/TC32
      IF(IBP.EQ.1) EED = BHT
      SVFRR = SGMR*VEL*EED

      IF(SVFRR.LT.0.D0) THEN
        PRINT  '(''SVFRR is NEGATIVE for '',2i4,'' X='',1Pd10.3)',
     *    zi,il,x
        STOP 'ERROR in SVFRR'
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
      CHARACTER QNMB*13

      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     *           NDIM=600,NPI=1000,NDIM4=NDIM*4)

      DIMENSION DEGN(NION,NTRMS),CI(NION,NTRMS,NTRMS),ENRG(NION,NTRMS)
      DIMENSION ENRG1(NION,NTRMS),NI(NION,NTRMS),NTRM(NION),NTRM0(NION),
     * NATRM(NION),NTOTRM(NION)

      COMMON /NZ/ NUCCH,NZ(NION),NMIN(NION)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /R/ ENRG1,ENRG,DEGN,CI
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /Z/RY,EI,ZI
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /IX/ TC,TC32,IX
      COMMON /EXCF/ A,B,C,D,E,F,NXN
      COMMON /PI/ PION(NION),QNMB(NION,NTRMS)
      COMMON /EXCOM/ CEXREG
      COMMON /COMCOE/ COMCOE,CKRAM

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
        SGM = (B+X1*E+X12*C)/(A+X12)/X1**D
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
        
       CASE (20)            ! high-n H-like levels
         Y = X1*DELE/ENRG1(ZI,IL)
         SGM = A*B*C/X1*DELE*D*(E*Y/(1+Y)+F*DLOG(1+Y))
         GOTO 56

       CASE (21)			! dipole-allowed from HeI NIFS
         OM = (A*DLOG(X1)+B+C*X1I+D*X12I+E*X1I*X12I)*(X1+1.D0)/(X1+F)

       CASE (22)			! dipole-forbidden from HeI NIFS
         OM = (A+B*X1I+C*X12I+D*X1I*X12I)*X12/(X12+E)

       CASE (23)			! spin-forbidden from HeI NIFS
         OM = (A+B*X1I+C*X12I+D*X1I*X12I)/(X12+E)

      END SELECT

      SGM=1.2D-15*OM/DEGN(ZI,IL)/X1/DELE

  56  CONTINUE
      IF (SGM .GT. SMX) SGM = SMX
c      IF (SGM .GT. SMX) print*,zi,il,iu,SGM
c      VEL = 5.93D7*DSQRT(U)
c      EED=1.9028317D-8*VEL
c      EED=EED*DEXP(-U/TC)/TC32
c      if(ibp.eq.1) eed=bht
      IF (IX.EQ.0.AND.U.LT.DELE) SGM=0.D0
      SVFX = SGM * U *  DEXP(-U/TC) * COMCOE *X1/X
      IF (IBP.EQ.1) SVFX = SGM * 5.93D7 * DSQRT(U) * BHT * X1/X
c      SVFX = SGM * VEL * EED * X1/X
      IF(IX.EQ.1) SVFX = SVFX * DEGN(ZI,IL)/DEGN(ZI,IU)

      IF(SVFX.LT.0.D0) THEN
        PRINT  '(''SVFX is NEGATIVE for '',3i4,'': X1= '',1pe10.3,
     *  /,''Sigma= '',1pe11.4,'' SVFX= '',1pe11.4,/,5(1pe11.4,1x))',
     *  zi, il, iu, x1, sgm, svfx,a,b,c,d,e
        STOP 'ERROR in SVFX'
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
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     *           NDIM=600,NPI=1000,NDIM4=NDIM*4)
      DIMENSION DEGN(NION,NTRMS),CI(NION,NTRMS,NTRMS),ENRG(NION,NTRMS)
      DIMENSION ENRG1(NION,NTRMS),NI(NION,NTRMS),NTRM(NION),NTRM0(NION),
     * NATRM(NION),NTOTRM(NION)
      COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /R/ ENRG1,ENRG,DEGN,CI
      COMMON /Z/ RY,EI,ZI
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

      SUBROUTINE FCT (YY,POP,DERY)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This subroutine calculates r.h.s. of the basic system of
****    differential equations dN/dt=A*N
**** called from DIFGEAR
**** output: DERY
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     *           NDIM=600,NPI=1000,NDIM4=NDIM*4)
      DIMENSION POP(NDIM),DERY(NDIM)
      COMMON /DMNSN/NDIM1
      COMMON /SCALE/ DSCL,SCL
      COMMON /INTEGR/ AMAT(NDIM,NDIM)

      DO i=1,NDIM1
        DERY(i) = 0.D0
      END DO

      DO i = 1,NDIM1
        DO j = 1,NDIM1
          DERY(i) = DERY(i) + AMAT(i,j)*POP(j)
        END DO
        DERY(i) = DERY(i)*DSCL
      END DO

      RETURN
      END

************************************************************************

      SUBROUTINE FCTSRC (YY,POP,DERY)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    This subroutine calculates r.h.s. of the basic system of
****    differential equations dN/dt=A*N
****    with source function for some level
**** called from DIFGEAR
**** output: DERY
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     *           NDIM=600,NPI=1000,NDIM4=NDIM*4)
      DIMENSION POP(NDIM),DERY(NDIM)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NION,NTRMS)
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /DMNSN/NDIM1
      COMMON /SCALE/ DSCL,SCL /SOURCE/ SRCAMP,TIMEND,ISOURC,ISRCLV
      COMMON /INTEGR/ AMAT(NDIM,NDIM)

      DO i=1,NDIM1
        DERY(i)=0.D0
      END DO

      IF (ISOURC.EQ.1) THEN                   ! Linear amount
        DERY(NMT(ISRCLV,1)) = SRCAMP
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
          DERY(i) = DERY(i) + AMAT(i,j)*POP(j)
        END DO
        DERY(i) = DERY(i)*DSCL
      END DO

      RETURN
      END


***********************************************************************

      SUBROUTINE AGGR (NMIN0,NMAX,LAG,EI,EI1,ZI,POP,NGNG,DEIT)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here calculated are the energies of the aggregates, oscillator 
****    strengths and all related to aggregates
**** output parameters: EI1,NGNG,DEIT,LAG,NMAX
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER ZI
      CHARACTER QNMB*13,QNMB0*13
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     *           NDIM=600,NPI=1000,NDIM4=NDIM*4)
      DIMENSION CI(NION,NTRMS,NTRMS),NI(NION,NTRMS),NTRM(NION)
     * ,ENRG(NION,NTRMS),DEGN(NION,NTRMS),ENRG1(NION,NTRMS)
     * ,POP(NDIM),NATRM(NION),NTOTRM(NION),NTRM0(NION)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NION,NTRMS)
      DIMENSION ENRG0(NION,NTRMS),QNMB0(NION,NTRMS),DEGN0(NION,NTRMS)
     * ,CI0(NION,NTRMS,NTRMS),KSI0(NION,NTRMS),KSIN0(NION,NTRMS)
     * ,BSMP0(NION,NTRMS,NTRMS,4),XCF0(NION,NTRMS,NTRMS,7)
     * ,ITPR0(NION,NTRMS),NI0(NION,NTRMS)
      COMMON /DATA0/ ENRG0,BSMP0,XCF0,DEGN0,CI0,KSI0,KSIN0,ITPR0
     *              ,NI0,QNMB0
      COMMON /R/ ENRG1,ENRG,DEGN,CI
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /NAG/NAGGROUT,NAGNAG(NION)
      COMMON /NINP/ TINI,DT,NAGGOUT,Ndt,NCROSS,NDDEP,NDIREC,NMNPP,NOPAC
     * ,NSPECT,NEED
      COMMON /DMTRM/NM1,NM2,NMT   /DMNSN/NDIM1
      COMMON /NZ/ NUCCH,NZ(NION),NMIN(NION)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /PI/ PION(NION),QNMB(NION,NTRMS)
      COMMON /LAGGR/ LAGGR(NION),NCONTL     /CIAG/ CIAG(NION,NTRMS)
      COMMON /ZMEAN/ZMEAN,Z2ION,ELOSST,RLOSST,RRLOST
      COMMON /EFFTMP/EFFTMP,EFFRAD,GAMINS,NOSPCT,IPROWD,NEXCL,ILNSPL

      RY = 13.6057D0
      BOHR = 0.529177D-08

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

        CASE DEFAULT 
          STOP 'ERROR: WRONG VALUE OF NCONTL'

      END SELECT

      EI1 = EI - DEIT         ! New ionization potential
      IF (EI1.LT.EI*.1D0) EI1=EI*.1D0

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

      IF(EI1.GT.ENRG0(ZI,NHIGH)) GOTO 24   ! go to aggregate

25    DO J1 = NHIGH,1,-1

        IF(ENRG(ZI,J1).LE.EI1) THEN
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
           PRINT '(a,i2,"/",i3.3,3x,a," * POP = ",1PE14.7)',
     *      '       <<< Level DISAPPEARED: ',ZI,J2,QNMB(ZI,J2),
     *      POP(NMT(ZI,J2))
           PC = PC+POP(NMT(ZI,J2))            ! collects lost populations
         ENDDO

         CALL TOTDIM(NSPMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT)

         DO J2=NMT(ZI,J1)+1,NDIM1       ! all levels from the NEW list 
           PP = POP(J2+LAG0-J1)         ! get old populations
           POP(J2) = PP
         ENDDO
           
         POP(NMT(ZI+1,1)) = POP(NMT(ZI+1,1)) + PC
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

      WRITE (QNMB(ZI,LAG),'('' Aggr.Zsp: '',I2)') ZI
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

************************************************************************

      SUBROUTINE READIN(FNINQ)

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here input information is read from files:
****    IN*.INP, BCFP.INP, EXCIT.INP, PARAM.INP, RREC.INP, ...
**** output: various arrays (with 0 at the end)
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

       IMPLICIT REAL*8 (A-H,O-Z)
       CHARACTER ELEM*2,LOPT*1,QNMB*13,QNMB0*13,CC6*2,FNINQ*7,QN*5
       INTEGER ZI
       LOGICAL LASER

       PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     *           NDIM=600,NPI=1000,NDIM4=NDIM*4,NEXTIN=10)

       DIMENSION NZ(NION),NTRM(NION),PION(NION),DEGN0(NION,NTRMS)
     *  ,NI(NION,NTRMS),ENRG(NION,NTRMS),NATRM(NION),DEGN(NION,NTRMS)
     *  ,QNMB(NION,NTRMS),NTRM0(NION),NTOTRM(NION),NI0(NION,NTRMS)
     *  ,ENRG0(NION,NTRMS),QNMB0(NION,NTRMS),ITPR0(NION,NTRMS)
     *  ,CI0(NION,NTRMS,NTRMS),XCF0(NION,NTRMS,NTRMS,7)
     *  ,ENRG1(NION,NTRMS),CI(NION,NTRMS,NTRMS),NHIGHN(NION)
       DIMENSION NMIN(NION),XX(11)
       DIMENSION A1(NION),B1(NION),C1(NION),KSI(NION,NTRMS),
     *  KSIN(NION,NTRMS),BSMP(NION,NTRMS,NTRMS,4)
     * ,KSI0(NION,NTRMS),KSIN0(NION,NTRMS),BSMP0(NION,NTRMS,NTRMS,4)

       COMMON /COMP/ COMP(NION,NTRMS)
       COMMON /RREC/ RR(NION,NNTRMS,11),EXTRA(NION,NNTRMS)
       COMMON /NZ/ NUCCH,NZ,NMIN
       COMMON /NAG/ NAGGROUT,NAGNAG(NION)
       COMMON /IONIZ/ BSMP,A1,B1,C1,KSI,KSIN
       COMMON /PROUT/ ITPR(NION,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
       COMMON /DATA0/ ENRG0,BSMP0,XCF0,DEGN0,CI0,KSI0,KSIN0,ITPR0
     *               ,NI0,QNMB0
       COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
       COMMON /TDPAR/ TEA,TEB,TEC,DENA,DENB,DENC,DEND,EDENA,EDENB,EDENC
     * ,EDEND,BCA,BCB,BCC,BPA,BPB,BPC,BFWA,BFWB,BFWC
     * ,TEV2A,TEV2B,TEV2C,PT2A,PT2B,PT2C
       COMMON /BEAM/ BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
       COMMON /DMNSN/ NDIM1
       COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
       COMMON /PI/ PION,QNMB
       COMMON /Z/ RY,EI,ZI
       COMMON /NINP/TINI,DT,NAGGOUT,NDT,NCROSS,NDDEP,NDIREC,NMNPP,NOPAC
     *  ,NSPECT,NEED
       COMMON /SCALE/ DSCL,SCL /SOURCE/ SRCAMP,TIMEND,ISOURC,ISRCLV
       COMMON /LAGGR/ LAGGR(NION),NCONTL
       COMMON /EXTDEP/ TIMEDP(NPI),TEMPDP(NPI),DENIDP(NPI),DENEDP(NPI)
     *  ,PCBEAM(NPI),CNBEAM(NPI),FWBEAM(NPI),RADIDP(NPI)
       COMMON /TOLER/ TOLII,TOLSI,TOLSM
       COMMON /EXCIT/ XCF(NION,NTRMS,NTRMS,7)
       COMMON /NNION/ ESCAPE(NION,NTRMS,NTRMS),NNION(NION,NATRMS)
       COMMON /R/ ENRG1,ENRG,DEGN,CI
       COMMON /EFFTMP/EFFTMP,EFFRAD,GAMINS,NOSPCT,IPROWD,NEXCL,ILNSPL
       COMMON /ELEM/ ELEM
       COMMON /MAZZ/ DMAZZ(2:NION,8)
       COMMON /EXTINP/ EXTINP(NEXTIN,5), ALASER(NEXTIN,0:8), NEXTRN, 
     *    NLASTR, LASER
       COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
       COMMON /READQU/ IADENZ
       COMMON /FBSPCT/ FBEUPP,FBELOW,IFBSPR,IFBPNT,IEFFI
       COMMON /PLANCK/ PLANCK,TEMPLN
 
      RY=13.6057D0
      QNMB0 = ' '
      QNMB  = ' '

**** READING CURRENT FILE 'IN*.INP'
      OPEN (20,FILE=FNINQ,ERR=400)
      
**** reading the first (technical) line
      READ (20,100) ELEM,NUCCH,NSPMIN,NSPMAX,NEXCL,NDDEP,NCONTL,
     *  NDIREC,NDEBUG,NAGGOUT,NCROSS,NAIOUT,SCL,IPR,IKU,IION,ICOMP,IREC,
     *  NMNPP,NOPAC,RADIUS,NSPECT,ISOURC,ISRCLV,SRCAMP,EFFTMP,EFFRAD,
     *  IPROWD,IADENZ,IFBSPR,NEED,ILNSPL,GAMINS,PLANCK,TEMPLN
100   FORMAT (A2,3I3,3I1,5I2,1PD6.0,2I2,2I1,I2,I3,I2,1PD8.1,3I2,1PD8.1
     * ,0P,f4.1,1x,f7.1,i3,i1,i1,i1,i1,1x,1PD8.1,1PD8.1,F7.1)

      READ (20,103) TOLII,TOLSI,TOLSM
      READ (20,104) TEA,TEB,TEC,TEV2A,TEV2B,TEV2C,PT2A,PT2B,PT2C
     *             ,BCA,BCB,BCC,BFWA,BFWB,BFWC,BPA,BPB,BPC
      BACKSPACE 20
      READ (20,105) DENA,DENB,DENC,DEND,EDENA,EDENB,EDENC,EDEND,DT,NDT

**** beam half width should be smaller than beam energy ****
      IF (BFWA.GT.2.D0*BCA) THEN
        PRINT *,"BFWA: ",BFWA,"  BCA: ",BCA
        STOP 'ERROR: --> BFWA/2 > BCA <--'
      ENDIF
      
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

102   FORMAT (I3,3I4,F9.3,1X,I4,1X,3F9.4)
103   FORMAT (20X,1PD7.0,11X,1PD7.0,10X,1PD7.0)
104   FORMAT (6(36X,1PD12.5,5X,1PD12.5,5X,1PD12.5,/))
105   FORMAT (2(36X,1PD12.5,5X,1PD12.5,5X,1PD12.5,/,36X,1PD12.5,/),
     * 5X,1PD8.1,17X,I5)


      NELMAX = MIN(NSPMAX,NUCCH)

      DO k = NSPMIN,NSPMAX
        READ (20,102,ERR=410) NZ(k),NTRM0(k),NATRM(k),NHIGHN(k),PION(k),
     *    LAGGR(k),A1(k),B1(k),C1(k)
        IF (NATRM(k).GT.NATRMS) 
     *   STOP 'ERROR in READIN: Number of auto states is too large. 
     *    Recompile...'
        IF (NTRM0(k).GT.NNTRMS) 
     *   STOP 'ERROR in READIN: Number of states is too large. 
     *    Recompile...'
      ENDDO

**********************************************
****  READING DATA FOR A SPECIFIC STATE   ****
****  NI - PRINCIPAL QUANTUM NUMBER       ****
**********************************************

      DO J=NSPMIN,NSPMAX
        READ (20,'(I3)') NZC
        IF(NUCCH-NZC) 681,683,683
681     READ (20,'(A11,26X,I1,D9.2)') QNMB(NZC,1),ITPR(NZC,1),
     *   COMP(NZC,1)
        ENRG(J,1)=0.
        DEGN(J,1)=1.
        CYCLE
683     DO 76 J1=1,NTRM0(NZC)
          READ (20,200,err=274) CC6,KSIN0(NZC,J1),NI0(NZC,J1),LOPT,
     *    KSI0(NZC,J1),QN,IDEGN,ENRG0(NZC,J1),ITPR(NZC,J1),
     *    COMP(NZC,J1),EXTRA(NZC,J1)

**** informing on extra processes added ****
          IF (DABS(EXTRA(NZC,J1)).GT.1D-50) 
     *      PRINT '(a,i2,a,i3,a,1P,E10.3/)',
     *      'Attention: EXTRA processes added for z =',
     *      NZC,' No =',J1,' Rate =',EXTRA(NZC,J1)

          IF (KSI0(NZC,J1).EQ.0) KSI0(NZC,J1)=1
          IF (IDEGN.LT.0) 
     *      STOP 'ERROR: Please check the statistical weights...'
          DEGN0(NZC,J1)=IDEGN
          WRITE (QNMB0(NZC,J1),201) CC6,KSIN0(NZC,J1),NI0(NZC,J1),LOPT,
     *      KSI0(NZC,J1),QN

****   checking the order of energies ****
          IF (J1.EQ.1) GOTO 76
          IF (ENRG0(J,J1).LE.ENRG0(J,J1-1)) THEN
            WRITE (*,'('' For Zsp='',I2,'' and state number='',
     *        I3,'' energy NOT GREATER than previous'')') J,J1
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
       IF(NATRM(NZC).EQ.0) CYCLE
       READ (20,*)
       DO 176 J2=NNTRMS+1,NNTRMS+NATRM(NZC)
         IF (NAIOUT.EQ.1) THEN 
           READ (20,*)
           CYCLE
         ENDIF
         READ (20,200,err=274) CC6,KSIN0(NZC,J2),NI0(NZC,J2),LOPT,
     *     KSI0(NZC,J2),QN,IDEGN,ENRG0(NZC,J2),ITPR(NZC,J2),COMP(NZC,J2)
         IF (KSI0(NZC,J2).EQ.0) KSI0(NZC,J2) = 1
         DEGN0(NZC,J2) = IDEGN
         WRITE (QNMB0(NZC,J2),201) CC6,KSIN0(NZC,J2),NI0(NZC,J2),LOPT,
     *     KSI0(NZC,J2),QN

****   checking the order of energies ****
         IF (J2.EQ.NNTRMS+1) GOTO 176
         IF (ENRG0(J,J2).LE.ENRG0(J,J2-1)) THEN
           WRITE (*,'('' For Zsp='',I2,'' and AUTO term/level number='',
     *       I3,'' energy NOT GREATER than previous'')') J,J2
           STOP 
     *     'ERROR in READIN: Please, change the order of energies...'
         ENDIF
176    CONTINUE
       IF (NAIOUT.EQ.1) NATRM(NZC) = 0
      END DO

920     CONTINUE

      DO J0 = NSPMIN,NSPMAX
        NMIN(J0)=1
        DO J01=1,NTRM0(J0)
          IF (NI0(J0,J01).GE.NMIN(J0)) NMIN(J0)=NI0(J0,J01)+1
        ENDDO
      ENDDO

      CLOSE(20)          !<--- Closing current input file

200   FORMAT(1X,A2,2I2,A1,I2,1X,A5,1X,I5,F14.5,1X,I1,2D9.2)
201   FORMAT(A2,I1,1X,I1,A1,I1,1X,A5)
202   FORMAT(I2,A1,1X,I2,A1,F3.1)

**** reading coll/osc strengths from 'EXCIT.INP' ****

      OPEN (35,FILE='EXCIT.INP',ERR=500)
      READ (35,*)
      READ (35,*)
1235  READ (35,*,END=1234,ERR=1029) 
     *  NC3,NC1,NC2,NC4,(XX(J),J=1,6),XOSC

      CI0(NC3,NC2,NC1)=XOSC

      DO J=1,6
        XCF0(NC3,NC2,NC1,J)=XX(J)
      ENDDO
      XCF0(NC3,NC2,NC1,7)=NC4    

      GOTO 1235

 1234 CLOSE(35)

****************************************************************
**** reading photoionization cross sections from 'RREC.INP' ****

      OPEN (35,FILE='RREC.INP',ERR=800)
1335  READ (35,*,END=1334) NZZ,NST,(XX(J),J=1,11)

      DO J = 1,11
        RR(NZZ,NST,J)=XX(J)
      ENDDO

      GOTO 1335
1334  CLOSE(35)


****************************************************************
**** reading dielectronic rates from 'MAZZ.INP' ****

      IF (IABS(NDIREC).EQ.3) THEN

        OPEN (35,FILE='MAZZ.INP',ERR=850)
1435    READ (35,*,END=1434) NZZ,NST,(XX(J),J=1,8)

        IF (NZZ.NE.NUCCH.OR.NST.GT.NSPMAX) GOTO 1435

        DO J = 1,8
          DMAZZ(NST,J) = XX(J)
        ENDDO

        GOTO 1435

1434    CLOSE(35)

      ENDIF


****************************************************************
**** reading extra rates from 'EXTRA.INP' ****

      IF (NDEBUG.EQ.2) THEN

        OPEN (35,FILE='EXTRA.INP',ERR=900)

        JI = 1
1445    READ (35,*,END=1444) (EXTINP(JI,JK),JK=1,5)
        JI = JI + 1
        GOTO 1445

1444    CLOSE (35)
        NEXTRN = JI - 1

      ENDIF
**********************************************************
**** reading laser intensities rates from 'LASER.INP' ****

      INQUIRE (FILE='LASER.INP',EXIST=LASER)
      IF (LASER) THEN

        OPEN (35,FILE='LASER.INP',ERR=950)

        JI = 1
1447    READ (35,*,END=1446) (ALASER(JI,JK),JK=0,8)
        JI = JI + 1
        GOTO 1447

1446    CLOSE (35)
        NLASTR = JI - 1

      ENDIF

**********************************************************
**** reading parameters for a FB-continuum spectrum   ****

      IF (IFBSPR.EQ.1) THEN

        OPEN (35,FILE='FBCONT.INP',ERR=1050)

        READ (35,*,ERR=1050) FBELOW,FBEUPP,IFBPNT,IEFFI

        CLOSE (35)

      ENDIF

****************************************************
**** reading ionization kinematics coefficients ****
**** a-la D.H.SAMPSON (Phys.Rev., A34,986,1986) ****
**** from 'BCFP.INP'                            ****

      OPEN (35,FILE='BCFP.INP',ERR=600)
      READ (35,*)
      READ (35,*)
1311  READ (35,*,END=1312) NB1,NB2,NB3,NB4,BS1,BS2,BS3,BS4

      IF((NB3-NB1).NE.1) 
     *  STOP 'ERROR in READIN: Check ion charges in BCFP.INP'
      BSMP0(NB1,NB4,NB2,1)=BS1
      IF (NINT(BS2).NE.BS2) THEN
        BSMP0(NB1,NB4,NB2,2)=BS2
        BSMP0(NB1,NB4,NB2,3)=BS3
        BSMP0(NB1,NB4,NB2,4)=BS4
      ENDIF
      IF (NB2.GT.NNTRMS.AND.NNION(NB1,NB2-NNTRMS).EQ.0.AND.BS1.LT.1.D8)
     *  NNION(NB1,NB2-NNTRMS)=NB4
      GOTO 1311
1312  CLOSE (35)

      IF (NDDEP.LT.2) GOTO 90


*****************************************************
**** reading external time-dependent temperature ****
**** and electron/ion density from 'PARAM.INP'   ****

      OPEN (35,FILE='PARAM.INP',ERR=700)
      NDT=-1
      READ (35,*)

      DO KP=1,NPI
        READ (35,*,END=1412,ERR=1412) TIMEDP(KP),TEMPDP(KP),DENIDP(KP)
     *   ,DENEDP(KP),PCBEAM(KP),CNBEAM(KP),FWBEAM(KP),RADIDP(KP)
        IF (KP.GT.1.AND.TIMEDP(KP).LE.TIMEDP(KP-1)) THEN
          PRINT *,'Time(K+1) <= Time(K) for K =',KP
          STOP 'ERROR in PARAM.INP: wrong times'
        ENDIF
        IF (PCBEAM(KP).GT.1.D0.AND.NDDEP.NE.3.AND.NDDEP.NE.5) THEN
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
          IF (NHIGHN(J)+NTRM0(J).GT.NNTRMS-1) 
     *      NHIGHN(J) = NNTRMS-1-NTRM0(J)
          NTRM0(J) = NTRM0(J)+NHIGHN(J)
          NNCUR = NMIN(J)-1

          DO J1 = NTRM0(J)-NHIGHN(J)+1,NTRM0(J)
**** principal quantum number
            NNCUR = NNCUR+1
            ENRG0(J,J1) = PION(J)-J*J*RY/NNCUR/NNCUR

            IF (ENRG0(J,J1).LT.ENRG0(J,NTRM0(J)-NHIGHN(J))) THEN
              PRINT *,' Energy for Z =',J,' n =',NNCUR,' is too small'
              STOP 'ERROR: HIGH-N (energy is too small)...'
            ENDIF

            WRITE (QNMB0(J,J1),'('' extra n = '',I2)') NNCUR

            NI0(J,J1) = NNCUR
            KSI0(J,J1) = 1
            BSMP0(J,1,J1,1) = 1.D0
            BSMP0(J,1,J1,2) = 0.D0
            BSMP0(J,1,J1,3) = 0.D0
            BSMP0(J,1,J1,4) = 0.D0

            RR(J,J1,1) = -1.D0
            DEGN0(J,J1) = NNCUR*NNCUR*LAGGR(J)
          
            DO J2=1,J1-1           !  lower level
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
              CI0(J,J1,J2) = 1.96*NI0(J,J2)/ANJ12/NI0(J,J1)/GX**3
     *                *(G0 + G1/GX + G2/GX/GX)
c		print *,NI0(J,J2),NI0(J,J1),CI0(J,J1,J2)

**** Beigman formulas
              XCF0(J,J1,J2,7) = 20
              XCF0(J,J1,J2,1) = 8.797e-17/J**4/NJ22
              XCF0(J,J1,J2,1) = XCF0(J,J1,J2,1)*0.7 ! my correction
              XCF0(J,J1,J2,2) = (NI0(J,J2)*NI0(J,J1)/DELN)**3
              XCF0(J,J1,J2,3) = J*J*RY/J**4
              XCF0(J,J1,J2,4) = (2.D0*NI0(J,J2)/SUMN)**3
              XCF0(J,J1,J2,5) = (1.D0-0.6D0/DELN)*(1.33D0+PP)
              XCF0(J,J1,J2,6) = (1.D0-0.25D0/DELN)/NI0(J,J2)/PP

c 
c The above formulas are worse than a simple van-Regemorter... 
c
              XCF0(J,J1,J2,7) = -1 
            ENDDO
          ENDDO

          NMIN(J) = NNCUR+1  
        
**** from here NTRM0 includes the aggregate...
          NTRM0(J) = NTRM0(J) + 1
**** ...but not for the nucleus
          IF((NZ(J)-1).EQ.NUCCH) NTRM0(J) = NTRM0(J)-1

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

        DO K13=NTRM0(K11)+1,NTRM0(K11)+NATRM(K11)
          ENRG(K11,K13) = ENRG0(K11,K13+NNTRMS-NTRM0(K11))
          QNMB(K11,K13) = QNMB0(K11,K13+NNTRMS-NTRM0(K11))
            NI(K11,K13) =   NI0(K11,K13+NNTRMS-NTRM0(K11))
          DEGN(K11,K13) = DEGN0(K11,K13+NNTRMS-NTRM0(K11))
        ENDDO

      ENDDO

      DO K1=NSPMIN,NSPMAX
        NAGNAG(K1)=1
        IF (NAGGOUT.LT.0.AND.K1.LT.NUCCH+1) THEN
          NTRM0(K1)=NTRM0(K1)-1
          NAGNAG(K1)=0
          CYCLE
        ENDIF
        IF(K1.EQ.NUCCH+1) NAGNAG(K1)=0
      ENDDO  

      RETURN

 400  STOP 'ERROR in READIN: when opening IN1'
 410  STOP 'ERROR: Probably old IN1.INP...'
 500  STOP 'ERROR in READIN: when opening EXCIT.INP'
 600  STOP 'ERROR in READIN: when opening BSFP.INP'
 700  STOP 'ERROR in READIN: when opening PARAM.INP'
 800  STOP 'ERROR in READIN: when opening RREC.INP'
 850  STOP 'ERROR in READIN: when opening MAZZ.INP'
 900  STOP 'ERROR in READIN: when opening EXTRA.INP'
 950  STOP 'ERROR in READIN: when opening LASER.INP'
1050  STOP 'ERROR in READIN: when opening/reading FBCONT.INP'

 274  PRINT 275,'ERROR in IN1.INP: Z=',NZC,' LEVEL=',J1
      STOP 'ERROR in IN1.INP'
 275  FORMAT(a,i3,a,i3)
1029  PRINT *,'Error in EXCIT.INP: ',NC3,NC1,NC2
      STOP 

      END


************************************************************************

      SUBROUTINE QUASI

cccccccccccccccccccccccccc
**** Basic subroutine ****
cccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)
      EXTERNAL SVFI3B,SVFX,SVFRR,SVFMI,FCT
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     * NDIM=600,NPI=1000,NDIM4=NDIM*4,NDIF=1200,NDIF4=NDIF*4,
     * NWORK1=12*NDIM+NDIM**2+50,NEXTIN=10)
      INTEGER ZI,ZIM
      LOGICAL LOGIC,LOGTDP,LOGBM,LOGIPR,LOGELM,LOGPRM,LASER
      CHARACTER QNMB*13,QNMB0*13,ANSW*1,FNAME1*18
      DIMENSION POPT(NION),POPTLTE(NION),NMAX(NION),NZ(NION)
     * ,POPTCE(NION),POPTST(NION)
      DIMENSION ENRG(NION,NTRMS),DEGN(NION,NTRMS),CI(NION,NTRMS,NTRMS)
     * ,NI(NION,NTRMS),PION(NION),ENRG1(NION,NTRMS),NTOTRM(NION)
     * ,CIAG(NION,NTRMS),DEIT(NION)
      DIMENSION POPLTE(NION,NTRMS),POPCE(NION,NTRMS),POPST1(NDIM)
      DIMENSION POPST(NDIM),POP(NDIM),ROBI(NION,NTRMS),ROB3B(NION,NTRMS)
      DIMENSION NTRM(NION),NTRM0(NION),NATRM(NION)
      DIMENSION PROBI(NION,NTRMS,NTRMS),PROB2I(NION,NTRMS),
     * PROBRR(NION,NTRMS),PROB3B(NION,NTRMS,NTRMS),PROBMI(NION,NION)
      DIMENSION PROBEX(NION,NTRMS,NTRMS),PROBDX(NION,NTRMS,NTRMS)
     * ,PRAD(NION,NTRMS,NTRMS),PROBDR(NION,1),PROBAI(NION,NTRMS,NTRMS)
     * ,PROBDC(NION,NTRMS,NTRMS),TAUNUL(NION,NTRMS,NTRMS)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NION,NTRMS),NAGNAG(NION)
      DIMENSION A1(NION),B1(NION),C1(NION),KSI(NION,NTRMS)
     * ,KSIN(NION,NTRMS),BSMP(NION,NTRMS,NTRMS,4),FCTRL(0:20)
      DIMENSION ENRG0(NION,NTRMS),QNMB0(NION,NTRMS),DEGN0(NION,NTRMS)
     * ,CI0(NION,NTRMS,NTRMS),KSI0(NION,NTRMS),KSIN0(NION,NTRMS)
     * ,BSMP0(NION,NTRMS,NTRMS,4),XCF0(NION,NTRMS,NTRMS,7)
     * ,ITPR0(NION,NTRMS),NI0(NION,NTRMS),LNTRMC(NION)
      DIMENSION ELOSS(NION),RLOSS(NION),ELEVLO(NDIM),COLEAV(NDIM)
      EQUIVALENCE (POPLTE,COMP)
      COMMON /COMP/ COMP(NION,NTRMS)
      COMMON /DATA0/ ENRG0,BSMP0,XCF0,DEGN0,CI0,KSI0,KSIN0,ITPR0
     *              ,NI0,QNMB0
      COMMON /RREC/ RR(NION,NNTRMS,11), EXTRA(NION,NNTRMS) 
     *       /RRCS/RXX(11),PH(6,0:5,5),NHYD
     *       /NZ/ NUCCH,NZ,NMIN(NION) /PI/ PION,QNMB(NION,NTRMS)
      COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /IONIZ/ BSMP,A1,B1,C1,KSI,KSIN
      COMMON /DMTRM/ NM1,NM2,NMT
      COMMON /LAGGR/ LAGGR(NION),NCONTL
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /KSI/ AA,BB,CC,UIL,BS,KS,IION
      COMMON /TDPAR/ TEA,TEB,TEC,DENA,DENB,DENC,DEND,EDENA,EDENB,EDENC
     * ,EDEND,BCA,BCB,BCC,BPA,BPB,BPC,BFWA,BFWB,BFWC
     * ,TEV2A,TEV2B,TEV2C,PT2A,PT2B,PT2C
      COMMON /BEAM/ BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /EXCIT/ XCF(NION,NTRMS,NTRMS,7)
      COMMON /R/ ENRG1,ENRG,DEGN,CI
      COMMON /CT/ T,TEND
      COMMON /Z/ RY,EI,ZI
      COMMON /CI/ DELE,CIC,IL,IU
      COMMON /DMNSN/ NDIM1
      COMMON /NINP/ TINI,DT,NAGGOUT,Ndt,NCROSS,NDDEP,NDIREC,NMNPP,NOPAC
     * ,NSPECT,NEED
      COMMON /NAG/ NAGGROUT,NAGNAG
      COMMON /CE/ PRAD,PROBI,PROBEX,PROBRR,PROBDX,PROBDR
      COMMON /IX/ TC,TC32,IX
      COMMON /SCALE/ DSCL,SCL /SOURCE/ SRCAMP,TIMEND,ISOURC,ISRCLV
      COMMON /PROUT/ ITPR(NION,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /TOLER/ TOLII,TOLSI,TOLSM
      COMMON /EXCF/ EXCF(6),NXN
      COMMON /EXTDEP/ TIMEDP(NPI),TEMPDP(NPI),DENIDP(NPI),DENEDP(NPI)
     *  ,PCBEAM(NPI),CNBEAM(NPI),FWBEAM(NPI),RADIDP(NPI)
      COMMON /CIAG/ CIAG
      COMMON /MLTION/ CONSTMI,MMI
      COMMON /NNION/ ESCAPE(NION,NTRMS,NTRMS),NNION(NION,NATRMS)
      COMMON /pop/ pop
      COMMON /ZMEAN/ZMEAN,Z2ION,ELOSST,RLOSST,RRLOST
      COMMON /EFFTMP/ EFFTMP,EFFRAD,GAMINS,NOSPCT,IPROWD,NEXCL
      COMMON /INTEGR/ AMAT(NDIM,NDIM)
      COMMON /EXCOM/ CEXREG
      COMMON /IONCOM/ CI3BI,CI3BR
      COMMON /COMCOE/ COMCOE,CKRAM
      COMMON /MAINQU/ NFILEV(NION,NTRMS)
       COMMON /EXTINP/ EXTINP(NEXTIN,5), ALASER(NEXTIN,0:8), NEXTRN, 
     *    NLASTR, LASER
      COMMON /READQU/ IADENZ
      COMMON /FBSPCT/ FBEUPP,FBELOW,IFBSPR,IFBPNT,IEFFI
      COMMON /PLANCK/ PLANCK,TEMPLN


      DATA FCTRL/1.D0,1.D0,2.D0,6.D0,24.D0,120.D0,720.,5040.,40320.,
     *   362880.,3628800.,39916800.,4.790016D+08,6.227020D+09,
     *   8.717829D+10,1.307674D+12,2.092279D+13,3.556874D+14,
     *   6.402373D+15,1.216451D+17,2.432902D+18/

      ALLOCATABLE WORKEAF(:)
      ALLOCATABLE FBSPCT(:)

**** some fundamental constants

      PI     = 3.1415926D0
      HPLNCK = 6.626D-27
      SLIGHT = 2.99792458D10
      ALN2   = 0.69314718D0
      TWOLN2 = 1.38629436D0
      ALFINE = 7.297353D-3
      AZERO  = 0.529177D-8
      CKRAM  = 64.D0*PI/3.D0/DSQRT(3.D0)*ALFINE*AZERO*AZERO

      LOGELM = NELMAX.EQ.NSPMAX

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
          DO K2 = 1,NTOTRM(K1)
            POP(NMT(K1,K2)) = COMP(K1,K2)
            TOT = TOT + POP(NMT(K1,K2))
          ENDDO
        ENDDO

        IF(DABS(TOT-1.D0) .GT. 1.D-3 .AND. ISOURC .EQ. 0) THEN
          PRINT '(''** TOTAL POPULATION not EQUAL 1!!! : '',1PD10.3)',
     *      TOT
          STOP 'ERROR in READIN: Please, check initial composition ...'
        ENDIF

*** setting initial Ne for pure atomic case

        IF(POP(NMT(1,1)).EQ.1) THEN
          POP(NMT(1,1))=0.999999999D0
          POP(NMT(2,1))=0.000000001D0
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
            WRITE (26,'(1X,F9.3,A,$)') -WL,'_'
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

           
      IF(K.EQ.NDT) KIPR = 1
      LOGIPR = ((K-1)/KIPR)*KIPR .NE. K-1
      IF(K.EQ.NDT.AND.IPR.EQ.6) LOGIPR = .FALSE.

************* setting current parameters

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
         TEVO = TEV
         TEV  = TEMPDP(K)
         ADEN = DENIDP(K)*TOT  ! to correctly describe the change in ion density when working with a source
         EDCN = DENEDP(K)
         BC   = CNBEAM(K)
         BFW  = FWBEAM(K)
         BP   = PCBEAM(K)

        CASE(4:5)
         T    = TIMEDP(K)
         TEVO = TEV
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


      IF (NDDEP.GE.2.AND.RADIDP(K).GT.1D-20) RADIUS = RADIDP(K)
      IF (BP.GT.1D-15)  PRINT 250, BP,BC,BFW
      IF (PT2.GT.1D-15) PRINT 260, PT2,TEV2

250   FORMAT (' *** ',1PE10.3,' Beam is ON at ',0P,F7.0,' and FW ',F7.0)
260   FORMAT (' *** ',1PE10.3,' 2nd Maxw is ON at ',0P,F7.0)

************* time-dependence

      LOGTDP=(DABS(TEB)+DABS(TEC)).GT.1.D-10.OR.
     *  (DABS(TEV2B)+DABS(TEV2C)).GT.1.D-10.OR.
     *  (DABS(PT2B)+DABS(PT2C)).GT.1.D-10.OR.
     *  (DABS(BCB)+DABS(BCC)).GT.1.D-10.OR.
     *  (DABS(BFWB)+DABS(BFWC)).GT.1.D-10.OR.
     *  (DABS(BPB)+DABS(BPC)).GT.1.D-10.OR.
     *  BP.GT.1.D-20.OR.
     *  PT2.GT.1.D-20

      LOGPRM = NDDEP.GE.2 .AND. TEVO.NE.TEV

      IF(PT2.LT.0.D0.OR.BP.LT.0.D0) STOP 'ERROR in QUASI: PT2 or BP < 0'
      LOGBM=BP.LT.1.D-20
      BLOW=BC-BFW/2.D0
      BUPP=BC+BFW/2.D0

      TEV32=TEV**1.5D0
      TEV232=TEV2**1.5D0

      TC=TEV            !<--------- current temperature------------------|
      TC32=TEV32        !<--------- and T**1.5 to be used in subroutines-|

      EDEN0=EDEN

      IF(PT2.LT.1.D-10) THEN
        TEV2=1.D-1    ! <------- THIS TO AVOID DIVIDE BY ZERO MESSAGE  ---|
        TEV232=1.D0   !                         WHEN PT2=0     -----------|
      ENDIF 

      COMCOE = 5.93D7**2 * 1.9028317D-8 / TC32

      CALL DENTEMP(POP,NDIM1,ADEN,CHDEN,EDEN,TEV,EDCN,T,
     *             RADIUS,NEXCL,NDDEP,TEV2,PT2)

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
      IF (SMX.GT.1.D-10) SMX = 1.D-08

c     SMX=1.D-12                             !  <-   MAX CROSS-SECTION

**** zeroing various arrays ****
      COLEAV = 0.D0
      PROB3B = 0.D0
      PROBRR = 0.D0
      PROBAI = 0.D0
      PROBDC = 0.D0
      PROBI  = 0.D0
      PROB2I = 0.D0
      ESCAPE = 1.D0
      A      = 0.D0
      AMAT   = 0.D0


      IF(K.NE.1) THEN
        COF=EDEN/EDEN0
      ELSE
        PROBEX=0.D0
        PROBDX=0.D0
        PRAD=0.D0
      ENDIF

*** AGGREGATE LEVELS ***
      IF (NDEBUG.EQ.1) THEN
        WRITE (3,*) 'Before aggregate:'
        DO KY=1,NDIM1
          WRITE (3,*) NM1(KY),NM2(KY),POP(KY),ENRG1(NM1(KY),NM2(KY))
        ENDDO
      ENDIF

      DO 251 L1=NSPMIN,NELMAX
       LNTRMC(L1)=0
       LGR = NTRM(L1)

       CALL AGGR(NMIN(L1),NMAX(L1),NTRM(L1),PION(L1)
     *          ,EI1,L1,POP,NAGNAG(L1),DEIT(L1))

       IF(NAGGROUT.EQ.1) RETURN

       CALL TOTDIM(NSPMIN,NSPMAX,NTRM,NATRM,NTOTRM,NDIM1,NM1,NM2,NMT)

       IF (NTRM(L1).NE.LGR) LNTRMC(L1)=1

       DO L2=1,NTOTRM(L1)
         IF (L2.EQ.NTRM(L1).AND.NAGNAG(L1).EQ.1) CYCLE
         L21 = L2
         IF (L2.GT.NTRM(L1)) L21 = L2 - NTRM(L1) + NNTRMS
         ENRG(L1,L2)  = ENRG0(L1,L21)
         ENRG1(L1,L2) = EI1 - ENRG(L1,L2)

**** ATTENTION!!!!!!! ****
**** ENRG1 for autoionizating states is calculated with respect to
**** the next ZI excited state

         IF (L2.GT.NTRM(L1)) THEN
c  first check energy
           ENRG1(L1,L2) = EI1 + ENRG0(L1+1,NNION(L1,L2-NTRM(L1))) 
     *                   - ENRG(L1,L2)
c  move population from disappearing autoionization state into
c  excited state of the next ion
           IF (ENRG1(L1,L2) .LT. 0.D0) THEN
             POP(NMT(L1+1,NNION(L1,L2-NTRM(L1)))) =
     *         POP(NMT(L1+1,NNION(L1,L2-NTRM(L1)))) + POP(NMT(L1,L2))
             POP(NMT(L1,L2)) = 0
           ENDIF
         ENDIF

* here ENRG0 ---- maybe better to use ENRG but... *
         DEGN(L1,L2) = DEGN0(L1,L21)
         KSI(L1,L2)  = KSI0(L1,L21)
         KSIN(L1,L2) = KSIN0(L1,L21)
         NI(L1,L2)   = NI0(L1,L21)
         QNMB(L1,L2) = QNMB0(L1,L21)
c        ITPR(L1,L2)=ITPR0(L1,L21)

         DO L3=L2+1,NTOTRM(L1)
           IF (L3.EQ.NTRM(L1).AND.NAGNAG(L1).EQ.1) CYCLE
           L31 = L3
           IF (L3.GT.NTRM(L1)) L31 = L3 - NTRM(L1) + NNTRMS
           CI(L1,L3,L2) = CI0(L1,L31,L21)

           DO L33=1,7
             XCF(L1,L3,L2,L33) = XCF0(L1,L31,L21,L33)
           ENDDO
         ENDDO

         DO L4=1,NTOTRM(L1+1)
           L41=L4
           IF (L4.GT.NTRM(L1+1)) L41=L4-NTRM(L1+1)+NNTRMS
           BSMP(L1,L4,L2,1)=BSMP0(L1,L41,L21,1)
           BSMP(L1,L4,L2,2)=BSMP0(L1,L41,L21,2)
           BSMP(L1,L4,L2,3)=BSMP0(L1,L41,L21,3)
           BSMP(L1,L4,L2,4)=BSMP0(L1,L41,L21,4)
         ENDDO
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

259   FORMAT ('  CURRENT Total Number of Levels =',I4)
258   FORMAT (/,'Time =',1PE15.8,' CURRENT Total Number of Levels =',I4)

*** setting dimensions for working array
      NWORK=12*NDIM1+NDIM1**2+50

*** printout of cross sections (rates for DR) ***
      IF(NCROSS.EQ.1.AND.K.EQ.1) CALL CSOUT(NAGNAG,CIAG)

      IF (IFBSPR.EQ.1.AND.K.EQ.NDT) THEN 
        ALLOCATE (FBSPCT(0:IFBPNT))
        DFBENR = (FBEUPP - FBELOW)/IFBPNT
        FBSPCT = 0.D0
      ENDIF

*----------------------------------------------
*             START RATE CALCULATIONS         *

********************************************************************
*   probabilities of collisional ionization (ZI,IL) -> (ZI+1,IU)   *
*   and 3-body recombination  -- inverse                                     *
********************************************************************

102   DO ZI = NSPMIN,NELMAX
        IF (IREC.EQ.10) EXIT
        IF (ZI.EQ.NELMAX.AND.LOGELM) EXIT
        
        DO IL = 1,NTOTRM(ZI)
          IF (IREC.EQ.12.AND.IL.GT.1) EXIT   ! <--- exclude ionization 
          						   ! <--- FROM excited states
          DO IU = 1,NTOTRM(ZI+1)  ! <-------- IMPORTANT POINT !!!!!!!!!!!!
            IF (IREC.EQ.13.AND.IU.GT.1) EXIT   ! <--- exclude ionization 
          	   					     ! <--- INTO excited states
            IF (IREC.EQ.11.AND.BSMP(ZI,IU,IL,1).LT.0.D0) CYCLE
            BS = DABS(BSMP(ZI,IU,IL,1))
            IF (BS.GT.1.D8) CYCLE         ! autoionization rate 
            IF (BS.LT.1.D-06.AND.IL.NE.NTRM(ZI)) CYCLE
            IF (IL.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1.AND.IU.GE.2) CYCLE ! aggregate - only into the ground state

            UIL = ENRG1(ZI,IL) + ENRG(ZI+1,IU)   ! ionization energy

            IF (IL.GT.NTRM(ZI)) THEN
              UIL = ENRG1(ZI,1) + ENRG(ZI+1,IU) - ENRG(ZI,IL)

**** exclude autoionization states above the ionization potential
**** problem: population disappear
              IF (ENRG1(ZI,IL).LT.0D0.OR.ENRG1(ZI+1,IU).LT.0D0) THEN
c            IF (UIL.LT.DEIT(ZI).AND.IL.GT.NTRM(ZI)) THEN
c              print '(a,i3,a,i3.3)','autoion LEVEL disapp: ',ZI,'/',IL
                PROBI(ZI,IU,IL)  = 0.D0
                PROB3B(ZI,IU,IL) = 0.D0
                CYCLE
              ENDIF
            ENDIF

**** scaling or calculated cross sections

            IF (BSMP(ZI,IU,IL,2).LT.1.D-50) THEN

              AA=A1(ZI)
              BB=B1(ZI)
              CC=C1(ZI)

            ELSE

              AA=BSMP(ZI,IU,IL,2)
              BB=BSMP(ZI,IU,IL,3)
              CC=BSMP(ZI,IU,IL,4)

            ENDIF

            KS = KSI(ZI,IL)
            IF (BSMP(ZI,IU,IL,1) .LT. 0.D0) KS = KSIN(ZI,IL)

**** ionization coefs from aggregate
            IF (IL.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) THEN

              KS = 1
              BS = 1
              IF (IREC.EQ.10) CYCLE

            ENDIF
          
            CI3BI = 6.51D-14/UIL/UIL*AA*KS*BS
            CI3BR = UIL*DEGN(ZI,IL)*EDEN/DEGN(ZI+1,IU)*1.655D-22/TC32

            IFAIL = 1
            IX=0
            PROBI(ZI,IU,IL) = EDEN*RATES(UIL,UPPLIM(UIL,TEV),
     *        'IONIZ',SVFI3B,LOGBM)

**** addition due to CX (effective ionization) ****

            IF (NDEBUG.EQ.2.AND.IU.EQ.1) THEN
              DO KF = 1,NEXTRN
                IF (EXTINP(KF,1).EQ.0) EXIT
                IF (EXTINP(KF,1).NE.ZI.OR.EXTINP(KF,2).NE.IL) CYCLE
                PROBI(ZI,IU,IL) = PROBI(ZI,IU,IL) + EXTINP(KF,5)*
     *            POP(NMT(NINT(EXTINP(KF,3)),NINT(EXTINP(KF,4))))*ADEN
              ENDDO
            ENDIF

            COLEAV(NMT(ZI,IL)) = COLEAV(NMT(ZI,IL)) + PROBI(ZI,IU,IL)

****  3-Body Recombination  ****
            IF (IREC.EQ.2.OR.IREC.EQ.4.OR.IREC.EQ.6.OR.IREC.EQ.10)
     *        GOTO 32
            XLIM1 = 0.01D0
            IX = 1
            PROB3B(ZI,IU,IL)=EDEN*RATES(XLIM1,UPPLIM(UIL,TEV)*2
     *       ,'3B-RECOMB',SVFI3B,LOGBM)

            COLEAV(NMT(ZI+1,IU)) = 
     *            COLEAV(NMT(ZI+1,IU)) + PROB3B(ZI,IU,IL)
          ENDDO
32        CONTINUE        

****  Double-electron Ionization  ****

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
          PROB2I(ZI,IL) = EDEN*RATES(DELE,UPPLIM(DELE,TEV),
     *                           'DBL-IONIZ',SVFMI,LOGBM)
****  Multi-electron Ionization (triple, quadruple, etc) ****
****
****  Here Some Coefficients May Be Dependent On The Ions Involved ****
830       IF (IREC.EQ.9.OR.IREC.EQ.10.OR.IREC.EQ.11.OR.ZI+3.GT.NSPMAX)
     *      CYCLE

          DO KMI=ZI+3,NSPMAX
                DELE=DELE+ENRG1(KMI-1,1)
                MMI=KMI-ZI         !<--------- ionization degree
                NELECT=NUCCH-ZI+1  !<--------- total number of electrons
                KSIS=2
                IF (NELECT.LE.2) KSIS=0
                KSIK=NELECT-KSIS

                IF (MMI.LE.KSIK) THEN
                  IZMI=FCTRL(KSIK)/FCTRL(MMI)/FCTRL(KSIK-MMI)
                ELSE
                  IZMI=FCTRL(KSIS)/FCTRL(MMI-KSIK)/FCTRL(KSIS-MMI+KSIK)
                ENDIF

                CONSTMI=3.52D-16/17.d0**(MMI-1.D0)*RY*RY/DELE/DELE*IZMI
                PROBMI(ZI,KMI) = EDEN*RATES(DELE,UPPLIM(DELE,TEV),
     *                             'MLT-IONIZ',SVFMI,LOGBM)
          ENDDO
        ENDDO
      ENDDO    !------------------------------------------------------|

*****************************************************************
***   PROBABILITIES OF RADIATIVE AND COLLISIONAL TRANSITIONS ****
***   (Z,IL)  <---->  (Z,IU)                                 ****
***   IL IS USED TO DENOTE LOWER LEVEL,                      ****
***   IU IS USED TO DENOTE UPPER LEVEL                       ****
***   PRAD(*,*), PROBEX(*,*), PROBDX(*,*)                    ****
*****************************************************************

      LOGIC=(.NOT.LASER).AND.(K.GT.1)
            
3037  DO ZI=NSPMIN,NELMAX

**** while TOTAL ION population is very small, ignore changes
**** in excitation rates (just for speed)
       IF (K.GE.2.AND.DABS(POPT(ZI)).LT.1D-25) CYCLE

       IF (NTRM0(ZI).EQ.1.AND.NATRM(ZI).EQ.0) CYCLE

       DO IL=1,NTOTRM(ZI)-1
         DO IU=IL+1,NTOTRM(ZI)

**** exclude autoionization states above the ionization potential
           IF (ENRG1(ZI,IL).LT.0D0 .OR. ENRG1(ZI,IU).LT.0D0) THEN
             PROBDX(ZI,IL,IU)  = 0.D0
             PROBEX(ZI,IU,IL) = 0.D0
             PRAD(ZI,IL,IU) = 0.D0
             CYCLE
           ENDIF

           IF (IL.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) THEN
             PROBDX(ZI,IL,IU) = 0.D0
             PROBEX(ZI,IU,IL) = 0.D0
             PRAD(ZI,IL,IU) = 0.D0
             CYCLE
           ENDIF

           IF (LOGTDP.OR.K.EQ.1.OR.LNTRMC(ZI).EQ.1) GOTO 42
           IF (LOGPRM) GOTO 42
**** rescaling (de)ex of non-aggr for constant temperature ****

           IF (LOGIC.AND.IU.NE.NTRM0(ZI)) THEN
             PROBDX(ZI,IL,IU) = PROBDX(ZI,IL,IU) * COF
             PROBEX(ZI,IU,IL) = PROBEX(ZI,IU,IL) * COF
           ENDIF

C  AGGR. STATE HAS DIP.-ALLOWED TRANS. TO  EACH STATE J OF THE SAME Z

**** fix high-n H-like levels cross sections pars at the very first step ****
42         DO KX = 1,6
             EXCF(KX) = XCF(ZI,IU,IL,KX)
           ENDDO

           NXN = XCF(ZI,IU,IL,7)+.01
 
           CIC = CI(ZI,IU,IL)
           DELE = DABS (ENRG(ZI,IU) - ENRG(ZI,IL))
 
           IF(IU.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) THEN
             CIC = CIAG(ZI,IL)
             NXN = -1                                       !<---  van Regemorter
             IF(IREC.EQ.10) CIC = 0.D0
           ENDIF
 
           IF ((.NOT.LOGTDP) .AND. (.NOT.LOGPRM) .AND. LOGIC .AND.
     *       IU.NE.NTRM0(ZI) .AND. LNTRMC(ZI).EQ.0) GOTO 1440

******  PROBABILITY OF DEEXCITATION   PROBDX (ZI,IL,IU) ******

           IX = 1                                    !<----  deexcitation
           CEXREG = 2.36D-13*DABS(CIC)/DELE/DELE  !VRegemorter
           PROBDX(ZI,IL,IU) = EDEN*RATES(0.d0,UPPLIM(DELE,TEV),
     *       'DE-EXCIT',SVFX,LOGBM)

******  PROBABILITY OF EXCITATION  PROBEX (ZI,IU,IL)    ******

           IX = 0                                       !<----  excitation
           PROBEX (ZI,IU,IL) = EDEN*RATES(DELE,UPPLIM(DELE,TEV),
     *      'EXCIT',SVFX,LOGBM)

**** laser photoabsorption
         IF (LASER) THEN
           DO KLA = 1, NLASTR
             IF (ALASER(KLA,1) .NE. ZI .OR. ALASER(KLA,2) .NE. IL
     *         .OR. ALASER(KLA,3) .NE. IU) CYCLE
             IF (T.LT.ALASER(KLA,7)) CYCLE
             IF (ALASER(KLA,0).EQ.1) THEN			! Rectangle
               IF (T.GT.ALASER(KLA,8)) CYCLE
               ALASINT = ALASER(KLA,4)
             ELSE IF (ALASER(KLA,0).EQ.2) THEN		! Gaussian
               ALASINT = 4.D0*ALASER(KLA,4)*
     *                  (1-DEXP(-2.D0*(T-ALASER(KLA,7))/ALASER(KLA,8)))*
     *                  DEXP(-2.D0*(T-ALASER(KLA,7))/ALASER(KLA,8))
             ENDIF
             FRQNCY = DELE*1.602D-12/HPLNCK		! transition frequency
             DNUD = FRQNCY*7.688D-5*DSQRT(EFFTMP*TEV/2.D0/NUCCH) ! Doppler FWHM
             IF (ALASER(KLA,5).EQ.0.D0) 
     *         ALASER(KLA,5) = SLIGHT*1d8/FRQNCY
             DNUL = ALASER(KLA,6)*SLIGHT*1d8/ALASER(KLA,5)/ALASER(KLA,5) ! laser FWHM
             SUM2SQ = DNUD*DNUD + DNUL*DNUL
             
             PROBEX (ZI,IU,IL) = PROBEX (ZI,IU,IL) +
     *         ALASINT*4.34D7*DELE*DELE*DABS(CIC)*
     *         SLIGHT*SLIGHT/2.D0/HPLNCK/FRQNCY**3*
     *         DSQRT(ALN2/SUM2SQ/PI)*
     *         DEXP(-2.D0*TWOLN2*
     *         (FRQNCY-SLIGHT*1d8/ALASER(KLA,5))**2/SUM2SQ)

             EXIT
           ENDDO
         ENDIF

1440     CONTINUE

         COLEAV(NMT(ZI,IL)) = COLEAV(NMT(ZI,IL)) + PROBEX(ZI,IU,IL)
         COLEAV(NMT(ZI,IU)) = COLEAV(NMT(ZI,IU)) + PROBDX(ZI,IL,IU)

******  EINSTEIN  A  COEFFICIENT   PRAD(ZI,IL,IU)       ******

        IF(ZI.EQ.NUCCH) GOTO 1442
        IF((CIC.GT.0.D0.AND.IU.NE.NTRM0(ZI)).OR.DABS(CIC).LT.1D-20) THEN
          PRAD(ZI,IL,IU) = 0.D0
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
        IF (NOPAC.GT.0.AND.K.GT.1) GAMMAN =
     *    (DABS(AMAT(NMT(ZI,IU),NMT(ZI,IU)))+
     *     DABS(AMAT(NMT(ZI,IL),NMT(ZI,IL))))/4/PI  

        DAMP = GAMMAN/GAMMA*.8325546D0            ! damping constant

        TAU0 = DSQRT(NUCCH/TEV/EFFTMP)*1.90D-12*
     *    DABS(CIC)/DELE*RADIUS*EFFION
        TAU0 = TAU0*
     *    (POP(NMT(ZI,IL))-DEGN(ZI,IL)/DEGN(ZI,IU)*POP(NMT(ZI,IU)))

**** escape factor from TRACE ****

        IF (TAU0.LT.0) THEN
          GT0 = 1.D0

        ELSE IF(DAMP.LT.0.005D0) THEN
          GT0=.6355*(2d0-.411*DEXP(-2.841D-3*TAU0))
     *         /(1D0+.7207*TAU0**0.9747)

        ELSE IF(DAMP.LT.0.025D0) THEN
          GT0=1.038*(2.D0-1.028*DEXP(-2.677D-3*TAU0))
     *        /(1D0+.7407*TAU0**.9751)

        ELSE IF(DAMP.LT.0.1D0) THEN
          GT0=1.836*(2d0-1.448*DEXP(-1.607D-3*TAU0))
     *        /(1D0+.7188*TAU0**.9471)

        ELSE IF(DAMP.LT.0.25D0) THEN
          GT0=2.170*(2D0-1.532*DEXP(-2.809D-3*TAU0))
     *        /(1D0+.701*TAU0**.9066)

        ELSE IF(DAMP.LT.0.5D0) THEN
          GT0=1.71*(2D0-1.401*DEXP(-3.709D-3*TAU0))
     *        /(1D0+.6887*TAU0**.8313)

        ELSE IF(DAMP.LT.1.D0) THEN
          GT0=1.419*(2D0-1.274*DEXP(-3.859D-3*TAU0))
     *        /(1D0+.6651*TAU0**.7783)

        ELSE
          GT0=1.352*(2D0-1.24*DEXP(-3.995D-3*TAU0))
     *        /(1D0+.599*TAU0**.7587)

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
         ENDIF

1443     TAUNUL(ZI,IL,IU) = TAU0
         ESCAPE(ZI,IL,IU) = GT0     

1441     PRAD(ZI,IL,IU) = 
     *     4.34D7*DELE*DELE*DEGN(ZI,IL)*DABS(CIC)/DEGN(ZI,IU)*GT0
c
c radiative losses are proportional to the ion density
c
c         RLOSS(ZI) = RLOSS(ZI) + 1.6022D-12*DELE*PRAD(ZI,IL,IU)*
c     *     POP(NMT(ZI,IU))*EFFION

**** photoexcitation and stimulated emission for
**** a Planck-like source with temperature Tp

         IF (PLANCK.GT.1D-5) THEN
	   PLDIST = 1.D0/(DEXP(DELE/TP)-1.D0)
	   PROBEX (ZI,IU,IL) = PROBEX (ZI,IU,IL) + 
     *       PRAD(ZI,IL,IU)*DEGN(ZI,IU)/DEGN(ZI,IL) * PLANCK * PLDIST
	   PRAD(ZI,IL,IU) = PRAD(ZI,IL,IU) * (1.D0 + PLANCK*PLDIST)
	 ENDIF

**** laser indused emission 
         IF (LASER) THEN
           DO KLA = 1, NLASTR
             IF (ALASER(KLA,1) .NE. ZI .OR. ALASER(KLA,2) .NE. IL
     *         .OR. ALASER(KLA,3) .NE. IU) CYCLE
             IF (T.LT.ALASER(KLA,7)) CYCLE
             IF (ALASER(KLA,0).EQ.1) THEN			 ! Rectangle
               IF (T.GT.ALASER(KLA,8)) CYCLE
               ALASINT = ALASER(KLA,4)
             ELSE IF (ALASER(KLA,0).EQ.2) THEN		         ! Gaussian
               ALASINT = 4.D0*ALASER(KLA,4)*
     *                  (1-DEXP(-2.D0*(T-ALASER(KLA,7))/ALASER(KLA,8)))*
     *                  DEXP(-2.D0*(T-ALASER(KLA,7))/ALASER(KLA,8))
             ENDIF
             FRQNCY = DELE*1.602D-12/HPLNCK		         ! transition frequency
             DNUD = FRQNCY*7.688D-5*DSQRT(EFFTMP*TEV/2.D0/NUCCH) ! Doppler FWHM
             IF (ALASER(KLA,5).EQ.0.D0) 
     *         ALASER(KLA,5) = SLIGHT*1d8/FRQNCY
             DNUL = ALASER(KLA,6)*SLIGHT*1d8/ALASER(KLA,5)/ALASER(KLA,5) ! laser FWHM
             SUM2SQ = DNUD*DNUD + DNUL*DNUL 
             PRAD(ZI,IL,IU) = PRAD(ZI,IL,IU) +
     *         ALASINT*4.34D7*DELE*DELE*DABS(CIC)*
     *         SLIGHT*SLIGHT/2.D0/HPLNCK/FRQNCY**3*
     *         DSQRT(ALN2/SUM2SQ/PI)*DEXP(-2.D0*TWOLN2*
     *         (FRQNCY-SLIGHT*1d8/ALASER(KLA,5))**2/SUM2SQ)*
     *         DEGN(ZI,IL)/DEGN(ZI,IU)

            EXIT
           ENDDO
         ENDIF

         IF (IREC.EQ.7) PRAD(ZI,IL,IU) = 0.D0

******** adding titles with optical depth to printout for files *****

         IF (K.EQ.1) THEN                          ! only at first step
           IF (IU.GT.NTRM(ZI)) THEN 
             IU1 = NNTRMS + IU - NTRM(ZI)
           ELSE
             IU1 = IU
           ENDIF
           IF (NOPAC.NE.0.AND.ITPR(ZI,IU1).GT.0) THEN   ! only for opacity calculations
             WRITE (NFILEV(ZI,IU1),'(2X,A13,8X,$)') QNMB(ZI,IL)
           ENDIF
         ENDIF
        ENDDO

      ENDDO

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

***********************************************************************
**** RADIATIVE RECOMBINATION TO ALL non-autoionizing states OF     ****
**** ION WITH Z-1 from ground state of Z                           ****
**** and Charge Exchange
***********************************************************************

 237  IF (IREC.EQ.1.OR.IREC.EQ.4.OR.IREC.EQ.5.
     *    OR.IREC.EQ.7.OR.IREC.EQ.10) GOTO 211
      XLIM1 = 0.01D0

      IU=1

      DO ZI = NSPMIN,NELMAX
        IF (ZI.EQ.NELMAX.AND.LOGELM) EXIT
        DO IL = 1,NTRM(ZI)
          BS = DABS(BSMP(ZI,IU,IL,1))
          EI = ENRG1(ZI,IL)
          IF (ZI.EQ.NUCCH) GOTO 1143
          IF (BS.LT.1.D-06.AND.IL.NE.NTRM(ZI)) GOTO 2111

** Kramers rate into all levels (up to infinity) included into aggregate
** from Shevelko & Pal'chikov, p.126

1145      IF (IL.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) THEN
            BT1 = ZI*ZI*RY/NMIN(ZI)/NMIN(ZI)/TEV
            EEI = DLOG(1.+(.562+1.4*BT1)/BT1/(1.+1.4*BT1))
            SM  = (DLOG(1.78*BT1)+EEI*(1.+BT1/NMIN(ZI)))*ZI*DSQRT(BT1)
            PROBRR(ZI,NTRM(ZI)) = SM*2.60D-14*NMIN(ZI)*EDEN*LAGGR(ZI)
            CYCLE
          ENDIF  
          IF (RR(ZI,IL,1).EQ.0.D0) CYCLE
** Kramers rate into high-n H-like states from Shevelko & Pal'chikov, p.126
          IF (RR(ZI,IL,1).EQ.-1.D0) THEN
            BETA = EI/TEV
            EEI = DLOG(1.+(.562+1.4*BETA)/BETA/(1.+1.4*BETA))
            PROBRR(ZI,IL) = 5.20D-14*ZI*BETA**1.5D0*EEI*EDEN*LAGGR(ZI)
** free-bound continuum
            IF (IFBSPR.NE.1.OR.K.NE.NDT) CYCLE
          ENDIF
                
          DO KX=1,11
            RXX(KX)=RR(ZI,IL,KX)
          ENDDO

          GOTO 1144
1143      IF (IL.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) GOTO 1145
          NHYD = NI(ZI,IL)
          RXX(1) = 3.D0

**** calculation of the RR continuum spectrum ****

1144      IF (IFBSPR.EQ.1.AND.K.EQ.NDT) THEN
          
            IF (IEFFI.EQ.0) THEN
              EFFION1 = ADEN
            ELSE
              EFFION1 = EDEN/ZMEAN
            ENDIF
            
            DO KFB = 0,IFBPNT
              FBENRG = FBELOW + DFBENR*KFB
              IF (EI.GT.FBENRG) CYCLE
              TMP1 = 1.602D-12*EFFION1*EDEN*FBENRG*
     *          SVFRR(FBENRG-EI)*POP(NMT(ZI+1,1))
              FBSPCT(KFB) = FBSPCT(KFB) + TMP1
            ENDDO
          
            IF (RR(ZI,IL,1).EQ.-1.D0.AND.ZI.NE.NUCCH) CYCLE
          ENDIF


          PROBRR(ZI,IL) = EDEN*RATES(XLIM1,UPPLIM(EI,TEV)*2,
     *     'RAD-REC',SVFRR,LOGBM) 

**** photoionization if a laser is present 
c		print*,ZI,IL,ALASINT,FRQNCY,FRQNCY*HPLNCK/1.602D-12,EI
	    DO KLA=1,NLASTR
             IF (T.LT.ALASER(KLA,7)) CYCLE
             IF (ALASER(KLA,0).EQ.1) THEN			! Rectangle
               IF (T.GT.ALASER(KLA,8)) CYCLE
               ALASINT = ALASER(KLA,4)
             ELSE IF (ALASER(KLA,0).EQ.2) THEN		! Gaussian
               ALASINT = 4.D0*ALASER(KLA,4)*
     *                  (1-DEXP(-2.D0*(T-ALASER(KLA,7))/ALASER(KLA,8)))*
     *                  DEXP(-2.D0*(T-ALASER(KLA,7))/ALASER(KLA,8))
             ENDIF
             FRQNCY = SLIGHT*1d8/ALASER(KLA,5)
             ENLAS = FRQNCY*HPLNCK/1.602D-12
          IF (ALASINT.GT.1.D-10.AND.ENLAS.GT.EI) THEN
c            print *,((JK,ALASER(KLA,JK)),JK=0,8)

c            print*,t,ALASER(KLA,7),ALASER(KLA,0),ALASER(KLA,8)
            IF (T.LT.ALASER(KLA,7)) GOTO 2233
            IF (ALASER(KLA,0).EQ.1.AND.T.GT.ALASER(KLA,8)) GOTO 2233
            IX = -1
c             print * ,zi,il,PROBI(ZI,1,IL)
            PROBI(ZI,1,IL) = PROBI(ZI,1,IL) + 
     *       ALASINT*SVFRR(ENLAS-EI)/FRQNCY/HPLNCK  ! here SVFRR is PHOTOIONIZATION
     								              ! cross section !!!
            IX = 0
c             print * ,zi,il,PROBI(ZI,1,IL)
          ENDIF


*********************************************************
**** Rates EXTRA(ZI,IL) simulate, e.g., charge exchange
**** and (ZI+1,1) --->>> (ZI,IL)
*********************************************************
2111      PROBRR(ZI,IL) = PROBRR(ZI,IL) + EXTRA(ZI,IL)
          ENDDO

2233      IF (NDEBUG.EQ.2) THEN
            DO KF = 1,NEXTRN
              IF (EXTINP(KF,1).EQ.0) EXIT
              IF (EXTINP(KF,3).NE.ZI .OR. EXTINP(KF,4).NE.IL) CYCLE
              PROBRR(ZI,IL) = PROBRR(ZI,IL) + EXTINP(KF,5)*
     *          POP(NMT(NINT(EXTINP(KF,1)),NINT(EXTINP(KF,2))))*ADEN
            ENDDO
          ENDIF


        ENDDO
      ENDDO
**** remove leftovers from laser
	ALASINT = 0.D0

***********************************************************
**** PROBABILITY OF DIELECTRONIC RECOMBINATION         ****
**** FOR IONS WITH _NO_ AUTOIONIZING STATES INCLUDED   ****
***********************************************************


211   IF (IREC.EQ.3.OR.IREC.EQ.5.OR.IREC.EQ.6
     *   .OR.IREC.EQ.7.OR.IREC.EQ.10) GOTO 212

      DO ZI=NSPMIN,NELMAX-1
        IF ((NUCCH-ZI+1.GT.13.AND.IABS(NDIREC).EQ.2).OR.NATRM(ZI).NE.0)
     *    CYCLE      !<------- Hahn formula for Nelectron <=13
        PROBDR(ZI,1) = DIELREC(TEV,IABS(NDIREC))
        IF (PT2.GT.1.D-10) 
     *    PROBDR(ZI,1)=(1.D0-PT2)*PROBDR(ZI,1)+
     *                 PT2*DIELREC(TEV2,IABS(NDIREC))
      ENDDO

****************************************************************
**** PROBABILITY OF AUTOIONIZATION AND DIELECTRONIC CAPTURE ****
****************************************************************

      DO ZI = NSPMIN,NELMAX-1
        IF (NATRM(ZI).EQ.0) CYCLE
        DO IL = NTRM(ZI)+1,NTOTRM(ZI)
          DO IU = 1,NTRM(ZI+1)
            IF (BSMP(ZI,IU,IL,1) .LT. 1.D8) CYCLE
**** exclude autoionization states above the ionization potential
            IF (ENRG1(ZI,IL) .LT. 0.D0 .OR. ENRG1(ZI+1,IU).LT.0D0) THEN
              PROBDC(ZI,IU,IL) = 0.D0
              PROBAI(ZI,IU,IL) = 0.D0
            ELSE
              PROBDC(ZI,IU,IL) = DICAPT(ZI,IU,IL)*EDEN
              PROBAI(ZI,IU,IL) = BSMP(ZI,IU,IL,1)
            ENDIF
          ENDDO
        ENDDO
      ENDDO

**** SOME PRINTOUT ****************************************

212   IF (LOGIPR) GOTO 224  !<---Selecting 5th or 10th or 20th

      WRITE (11,20)
      DO KK=NSPMIN,NSPMAX
       PRMIKK=0.D00
       IF (KK+3.GT.NSPMAX) GOTO 2520

       DO KK1=KK+3,NSPMAX
         PRMIKK=PRMIKK+PROBMI(KK,KK1)
       ENDDO

2520   CONTINUE

        RRTMP=0.D0 !<--- rad rec
        RITMP=0.D0 !<--- ion

       DO KL=1,NTOTRM(KK)
         ROBI(KK,KL)=0.D0
         ROB3B(KK,KL)=0.D0

         DO JJ=1,NTOTRM(KK+1)
           ROB3B(KK,KL)=ROB3B(KK,KL)+PROB3B(KK,JJ,KL)
           ROBI(KK,KL)=ROBI(KK,KL)+PROBI(KK,JJ,KL)
         ENDDO

         RRTMP = RRTMP + PROBRR(KK,KL)
         IF (DABS(POP(NMT(KK,1))) .GT. 1D-50) 
     *     RITMP = RITMP + ROBI(KK,KL)*POP(NMT(KK,KL))/POP(NMT(KK,1))

         IDR = 0
         IF (KL .EQ. NTRM(KK). AND .NDIREC.GT.0) IDR = 1
         IF (KL .EQ. 1. AND .NDIREC.LT.0) IDR = 1
         IMI = 0
         IF (KL .EQ. 1) IMI = 1
         WRITE (11,21,ERR=2244) NMT(KK,KL),KK,KL,QNMB(KK,KL),
     *     POP(NMT(KK,KL)),
     *     DEGN(KK,KL)+.001,ENRG(KK,KL),ENRG1(KK,KL),ROBI(KK,KL),
     *     PROB2I(KK,KL),PRMIKK*IMI,ROB3B(KK,KL),PROBRR(KK,KL),
     *     PROBDR(KK,1)*IDR
        ENDDO

      ENDDO
  20  FORMAT
     *(' Lvl   Z/No     State           Pop       DEGN       E    ',
     * '     E1',6X,'PROBI',5X,'PROB2I',4X,'PROBMI',4X,'PROB3B',
     *       4X,'PROBRR',4X,'PROBDR')
  21  FORMAT(I4,2X,I2.2,'/',I2.2,3X,A13,1P,2(1X,E9.2),0P,2(1X,F9.4),
     * 6(1X,1PE9.2))
224   CONTINUE

********************************************************
***   LOADING OF MATRIX  AMAT(NMT(K2,J),NMT(K1,I))  ****
***   COEFFICIENTS OF RATE EQUATIONS.               ****
***   K1,I - INITIAL STATE, K2,J - FINAL STATE      ****

      DO 15 ZI = NSPMIN,NSPMAX

      IF (ZI+3.GT.NSPMAX) GOTO 1517

**** MULTIPLE IONIZATION ****

      DO ZIM = ZI+3,NSPMAX
        AMAT(NMT(ZIM,1),NMT(ZI,1)) = 
     *    AMAT(NMT(ZIM,1),NMT(ZI,1)) + PROBMI(ZI,ZIM)
        AMAT(NMT(ZI,1),NMT(ZI,1))  = 
     *    AMAT(NMT(ZI,1),NMT(ZI,1))  - PROBMI(ZI,ZIM)
        ENDDO

1517  IF (ZI.EQ.NELMAX) GOTO 1515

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
          DO KG=1,2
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

1515  DO 15 I=1,NTOTRM(ZI)

****  DOUBLE IONIZATION  ****
       IF (ZI+2.GT.NSPMAX) GOTO 1616
       AMAT(NMT(ZI+2,1),NMT(ZI,I)) = PROB2I(ZI,I)
       AMAT(NMT(ZI,I),NMT(ZI,I))=AMAT(NMT(ZI,I),NMT(ZI,I))-PROB2I(ZI,I)
        
1616    IF (ZI.EQ.NELMAX.AND.LOGELM) GOTO 617

      DO I1=1,NTOTRM(ZI+1)

**** IONIZATION + 3-BODY RECOMBINATION + AUTOIONIZATION ****
**** + DIELECTRONIC CAPTURE                             ****
       AMAT(NMT(ZI+1,I1),NMT(ZI,I)) = 
     *   AMAT(NMT(ZI+1,I1),NMT(ZI,I))+PROBI(ZI,I1,I)+PROBAI(ZI,I1,I)
       AMAT(NMT(ZI,I),NMT(ZI+1,I1)) =
     *   AMAT(NMT(ZI,I),NMT(ZI+1,I1))+PROB3B(ZI,I1,I)+PROBDC(ZI,I1,I)
       AMAT(NMT(ZI+1,I1),NMT(ZI+1,I1))=
     *   AMAT(NMT(ZI+1,I1),NMT(ZI+1,I1))-PROB3B(ZI,I1,I)-PROBDC(ZI,I1,I)
       AMAT(NMT(ZI,I),NMT(ZI,I)) = 
     *   AMAT(NMT(ZI,I),NMT(ZI,I)) - PROBI(ZI,I1,I) - PROBAI(ZI,I1,I)
      ENDDO

**** RADIATIVE RECOMBINATION ****
      IF (I.GT.NTRM(ZI)) GOTO 617
       AMAT(NMT(ZI,I),NMT(ZI+1,1)) = 
     *   AMAT(NMT(ZI,I),NMT(ZI+1,1)) + PROBRR(ZI,I)
       AMAT(NMT(ZI+1,1),NMT(ZI+1,1)) = 
     *   AMAT(NMT(ZI+1,1),NMT(ZI+1,1)) - PROBRR(ZI,I)

617   DO 15 J=I+1,NTOTRM(ZI)
**** EXCITATION + DE-EXCITATION + RADIATIVE DECAY ****
       AMAT(NMT(ZI,I),NMT(ZI,J)) = PROBDX(ZI,I,J) + PRAD(ZI,I,J)
       AMAT(NMT(ZI,J),NMT(ZI,I)) = PROBEX(ZI,J,I)
       AMAT(NMT(ZI,I),NMT(ZI,I)) = 
     *   AMAT(NMT(ZI,I),NMT(ZI,I)) - PROBEX(ZI,J,I)
       AMAT(NMT(ZI,J),NMT(ZI,J)) = 
     *   AMAT(NMT(ZI,J),NMT(ZI,J)) - PROBDX(ZI,I,J) - PRAD(ZI,I,J)
  15  CONTINUE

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
        IF (POPT(I1).EQ.0.D0) POPTI=1
        
        AMIN = 0.D0
        DO IV = 1,NDIM1
          AMIN = AMIN + AMAT(I,IV)*POP(IV)
        ENDDO
        AMIN = AMIN - AMAT(I,I)*POP(I)
        
        WRITE(11,157) I,I1,I2,QNMB(I1,I2),ENRG(I1,I2),
     *    POP(I),POP(I)/POPTI,AMAT(I,I),AMAT(I,I)*POP(I),AMIN,
     *    ELEVLO(I),COLEAV(I)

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
172    IF (I2.GT.J2) THEN 
         WRITE (11,'(I3,1X,"(",I2.2,"/",I2.2,")",1X,A13,''  Exc:'',
     *    1PE9.2,32x,''@  Dxc:'',1PE9.2,''  Rad:'',1PE9.2,
     *    ''  Tau:'',1PE9.2)') 
     *    J,J1,J2,QNMB(J1,J2),PROBEX(I1,I2,J2)*POPJ,
     *    PROBDX(I1,J2,I2)*POPI,PRAD(I1,J2,I2)*POPI,TAUNUL(I1,J2,I2)
       ELSE
         WRITE (11,'(I3,1X,"(",I2.2,"/",I2.2,")",1X,A13,''  Dxc:'',
     *    1PE9.2,''  Rad:'',1PE9.2,''  Tau:'',1PE9.2,
     *    2x,''@  Exc:'',1PE9.2)') 
     *    J,J1,J2,QNMB(J1,J2),PROBDX(I1,I2,J2)*POPJ,
     *    PRAD(I1,I2,J2)*POPJ,TAUNUL(I1,I2,J2),PROBEX(I1,J2,I2)*POPI
       ENDIF
       GOTO 179
171    IF (J1+1.EQ.I1) THEN
       IF (J2.EQ.NTRM(J1).AND.I2.EQ.1) THEN
         WRITE (11,'(I3,1X,"(",I2.2,"/",I2.2,")",1X,A13,''  Ion:'',
     *    1PE9.2,32x,''@  RaR:'',1PE9.2,''  3bR:'',1PE9.2,
     *    ''  DiR:'',1PE9.2)') J,J1,J2,QNMB(J1,J2),PROBI(J1,I2,J2)*POPJ,
     *    PROBRR(J1,J2)*POPI,PROB3B(J1,I2,J2)*POPI,PROBDR(J1,1)*POPI
       ELSE IF(J2.GT.NTRM(J1).AND.I2.EQ.1) THEN
         WRITE (11,'(I3,1X,"(",I2.2,"/",I2.2,")",1X,A13,''  Aut:'',
     *    1PE9.2,32x,''@  DiR:'',1PE9.2)') 
     *    J,J1,J2,QNMB(J1,J2),PROBAI(J1,I2,J2)*POPJ,
     *    PROBDC(J1,I2,J2)*POPI
       ELSE IF(I2.EQ.1) THEN
         WRITE (11,'(I3,1X,"(",I2.2,"/",I2.2,")",1X,A13,''  Ion:'',
     *    1PE9.2,32x,''@  RaR:'',
     *      1PE9.2,''  3bR:'',1PE9.2)') 
     *    J,J1,J2,QNMB(J1,J2),PROBI(J1,I2,J2)*POPJ,
     *    PROBRR(J1,J2)*POPI,PROB3B(J1,I2,J2)*POPI
       ELSE 
         WRITE (11,'(I3,1X,"(",I2.2,"/",I2.2,")",1X,A13,''  Ion:'',
     *    1PE9.2,32x,''@  3bR:'',1PE9.2)') 
     *    J,J1,J2,QNMB(J1,J2),PROBI(J1,I2,J2)*POPJ,PROB3B(J1,I2,J2)*POPI
       ENDIF
      ELSE 
       IF (I2.EQ.1) THEN
        IF (J1.EQ.I1-2) THEN
           WRITE (11,'(I3,1X,"(",I2.2,"/",I2.2,")",1X,A13,''  DIn:'',
     *      1PE9.2,32x,''@'')') J,J1,J2,QNMB(J1,J2),
     *      PROB2I(J1,J2)*POPJ
        ELSE IF(J1+2.LT.I1.AND.J2.EQ.1) THEN
           WRITE (11,'(I3,1X,"(",I2.2,"/",I2.2,")",1X,A13,''  MIn:'',
     *      1PE9.2,32x,''@'')') J,J1,J2,QNMB(J1,J2),PROBMI(J1,I1)*POPJ
        ENDIF
       ENDIF
      ENDIF
        GOTO 179
173   IF (J1-1.EQ.I1) THEN
       IF (J2.EQ.1) THEN
          IF (I2.EQ.NTRM(I1)) THEN
           WRITE (11,'(I3,1X,"(",I2.2,"/",I2.2,")",1X,A13,''  RaR:'',
     *      1PE9.2,''  3bR:'',1PE9.2,''  DiR:'',1PE9.2,''  @  Ion:'',
     *      1PE9.2)') J,J1,J2,QNMB(J1,J2),PROBRR(I1,I2)*POPJ,
     *      PROB3B(I1,J2,I2)*POPJ,PROBDR(I1,1)*POPJ,
     *      PROBI(I1,J2,I2)*POPI
          ELSE IF(I2.GT.NTRM(I1)) THEN
           WRITE (11,'(I3,1X,"(",I2.2,"/",I2.2,")",1X,A13,''  RaR:'',
     *      1PE9.2,''  3bR:'',1PE9.2,''  Dic:'',1PE9.2,2x,''@  Ion:'',
     *      1PE9.2,''  Aut:'',1PE9.2)') J,J1,J2,QNMB(J1,J2),
     *      PROBRR(I1,I2)*POPJ,PROB3B(I1,J2,I2)*POPJ,
     *      PROBDC(I1,J2,I2)*POPJ,PROBI(I1,J2,I2)*POPI,
     *      PROBAI(I1,J2,I2)*POPI
          ELSE
           WRITE (11,'(I3,1X,"(",I2.2,"/",I2.2,")",1X,A13,''  RaR:'',
     *      1PE9.2,''  3bR:'',1PE9.2,17x,''@  Ion:'',1PE9.2)') 
     *      J,J1,J2,QNMB(J1,J2),PROBRR(I1,I2)*POPJ,
     *      PROB3B(I1,J2,I2)*POPJ,PROBI(I1,J2,I2)*POPI
          ENDIF
         ELSE 
           WRITE (11,'(I3,1X,"(",I2.2,"/",I2.2,")",1X,A13,''  3bR:'',
     *      1PE9.2,32x,''@  Ion:'',1PE9.2)') J,J1,J2,
     *      QNMB(J1,J2),PROB3B(I1,J2,I2)*POPJ,PROBI(I1,J2,I2)*POPI
         ENDIF
        ENDIF 
179   CONTINUE
      
       
        ENDDO
      ENDDO
 157  FORMAT(/,'  I   Z/#    Conf   State      Energy    Pop',
     * '      Pop/Ion      A      Outflux   Influx     ELoss   CollDep',
     * /,I3,1X,'(',I2.2,'/',I2.2,')',1X,A13,3X,F9.4,7(1X,1PD9.2),/)
 160  FORMAT (I3,1X,F9.4,1X,I3,1X,F9.4,1P,5(1x,D10.3))
101   CONTINUE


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
      IF ((NCROSS.EQ.2.OR.NCROSS.EQ.3).AND.K.EQ.1) GOTO 85
      
 99   IFAIL = -1
      PRINT '(a,i4,a,i4,a)',
     *   "       Step No.",k," of ",ndt,"..."
      TOTIN = 0.D0
      DO KQ = 1,NDIM1
       TOTIN = TOTIN+POP(KQ)
      END DO

**************************************************
485   T=T*SCL                    ! Scaling times
      TEND=TEND*SCL
**************************************************

	ALLOCATE (WORKEAF(NWORK))

      CALL DIFGEAR(T,TEND,NDIM1,POP,TOLSI,FCT,WORKEAF,NWORK,IFAIL)

	DEALLOCATE (WORKEAF)

**************************************************
      T=T*DSCL                   ! Rescaling times back
      TEND=TEND*DSCL
**************************************************

**** start fighting computational problems... ****
      IF(IFAIL.NE.0) THEN
        IF(TOLSI.LT.0.D0) THEN
          TOLSI = -TOLSI
          PRINT '('' TOLSI has changed the sign. Fixed...'')'
          GOTO 485
        ELSEIF (IFAIL.GE.7) THEN
          PRINT *,'IFAIL=',IFAIL,' : Exiting...'
          EXIT
        ENDIF

        PRINT '('' At exit from S/R D02EAF IFAIL='',I2,
     *   ''  ***  Continue? (Y/N):'',$)', IFAIL
        READ (*,'(A1)') ANSW

        IF(ANSW.NE.'Y'.AND.ANSW.NE.'y') THEN 
          TEND = T
          GOTO 167
        ENDIF

        PRINT '('' TOLSI(old)='',1PD8.1,
     *   '' Change TOLSI and come back? (Y/N):'',$)',TOLSI
        READ (*,'(A1)') ANSW
        IF(ANSW.NE.'Y'.AND.ANSW.NE.'y') GOTO 84
        PRINT '('' * TOLSI(new)='',$)'
        READ (*,*) TOLSI
        GOTO 99
84      PRINT '('' SCL(old)='',1PD6.0,
     *   '' Change SCALE FACTOR and come back? (Y/N):'',$)',SCL
        READ (*,'(A1)') ANSW
        IF(ANSW.NE.'Y'.AND.ANSW.NE.'y') GOTO 85
        PRINT '('' * SCL(new) = '',$)'
        READ (*,*) SCL
        DSCL = 1.D0/SCL
        GOTO 99
      ENDIF

**** PRINTOUT ****

85    NMINPOP = 1

      TOT=0.D0
      DO LY=1,NDIM1
        IF (POP(LY).GT.POP(NMINPOP)) NMINPOP = LY  !<-- for STEADY
        IF(POP(LY).LT.-1.D-20) THEN
          PRINT '('' POPULATION OF THE LEVEL WITH ZSP='',I2,'' AND #='',
     *    I3,''  IS very NEGATIVE: '',1PD15.7)',NM1(LY),NM2(LY),POP(LY)
          PRINT '('' Try to decrease the time step...'')'
          STOP 'ERROR in QUASI'
        ENDIF 
        TOT=TOT+POP(LY)
      ENDDO

      WRITE (12,*) '    TOTin = ',totin,'*** TOTout = ',TOT
      IF (NDEBUG.EQ.1) print *,'  totin=',totin,' **  totout=',tot
      
      IF (NM1(NMINPOP).GE.NSPMIN+2) THEN
        NMINPOP = NMT(NM1(NMINPOP)-1,1)
        IF (NMNPP.NE.0) NMINPOP = NMNPP
      ELSE
        NMINPOP = NMT(NSPMIN+1,1)
      ENDIF
      
      NMNPOP1 = NMT(NM1(NMINPOP)-1,1)
      IF (NM1(NMINPOP).EQ.NSPMIN) NMNPOP1 = NMT(NM1(NMINPOP)+1,1)

      CALL STEADY(NDIM1,POPST,NMINPOP)
      CALL LTE(POPLTE)

*** Return with CRE or LTE pops as initial composition

cold       IF (IOLD.EQ.0.AND.NCROSS.GT.1.AND.K.EQ.1) THEN
       IF ((NCROSS.EQ.2.OR.NCROSS.EQ.3).AND.K.EQ.1) THEN
         IF (NCROSS.EQ.2) THEN
           POP = POPST
         ELSE IF (NCROSS.EQ.3) THEN
           DO K116 = 1,NDIM1
             POP(K116) = POPLTE(NM1(K116),NM2(K116))
           ENDDO
         ENDIF
         NCROSS = 0
         GOTO 99
       ENDIF

       IF (ISOURC.EQ.0) THEN
         DO K8=1,NDIM1
           POP(K8)=DABS(POP(K8))/TOT   !<------    Restoring total population = 1
         ENDDO
       ENDIF
       
c      IF (LOGIPR) CYCLE  !<---Selecting 5th or 10th or 20th
       CALL COR(POPCE)

*** Spectrum at every NSPECTth step ***

      IF(NSPECT.GE.1) THEN
        IF ((NSPECT.GE.2.AND.
     *   (NSPECT.EQ.99.OR.K.EQ.(K/NSPECT)*NSPECT.OR.K.EQ.NDT)).OR.
     *   (NSPECT.GE.1.AND.K.EQ.NDT)) THEN
          IF (NOSPCT.GT.0) THEN
            WRITE (FNAME1,114) TEND,'.spc'
            PRINT *,' Making spectrum file ',FNAME1,'...'
            OPEN (16,FILE=FNAME1)
          ENDIF
          CALL SATSP(0,'',ISPCTR,ITOTLN)
          IF (NOSPCT.GT.0) CLOSE (16)
        ENDIF
      ENDIF
      
114   FORMAT (1PE14.8,a4)

      IF(ICOMP.EQ.0) GOTO 728

*** Output for a given time      

      WRITE (FNAME1,'(1PE14.8,".dat")') TEND
      OPEN  (27,FILE=FNAME1)
      WRITE (27,'(2X,"No.",2X,"Z/No ",5X,"Pop",9X,"LTE",7X,"Pop/LTE",
     *    6X,"Corona",5X," CRE  ")')
      DO KIT=1,NDIM1
        WRITE(27,'(I4,2X,I2,"/",I2.2,5(1X,1PE11.3E3))')
     *   KIT,NM1(KIT),NM2(KIT),POP(KIT),POPLTE(NM1(KIT),NM2(KIT)),
     *   POP(KIT)/POPLTE(NM1(KIT),NM2(KIT)),POPCE(NM1(KIT),NM2(KIT)),
     *   POPST(KIT)
      ENDDO
      CLOSE (27)

728   WRITE(13,318) TEND,(POP(nmt(jy,1)),jy=NSPMIN,NSPMAX)

      IF (IADENZ.EQ.0) THEN
        ADEN1Z = ADEN
        ADEN2Z = 1.D0
      ELSE IF (IADENZ.EQ.1) THEN
        ADEN1Z = EDEN/ZMEAN
        ADEN2Z = EDEN/ZMEAN
      ENDIF

      DO L1 = NSPMIN,NSPMAX
        POPT(L1)    = 0.D0
        POPTLTE(L1) = 0.D0
        POPTCE(L1)  = 0.D0
        POPTST(L1)  = 0.D0
        DO L2 = 1,NTOTRM(L1)
          POPTLTE(L1) = POPTLTE(L1) + POPLTE(L1,L2)
          POPTCE(L1) = POPTCE(L1) + POPCE(L1,L2)
          POPTST(L1) = POPTST(L1) + POPST(NMT(L1,L2))
          POPT(L1)   = POPT(L1) + POP(NMT(L1,L2))
        ENDDO
      ENDDO

      WRITE (17,'(1pE14.7,$)') TEND
      WRITE (18,'(1pE14.7,$)') TEND
      
      ISELFN = 0
      
      COLEAV = 0.D0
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
          DO M21 = 1,NTOTRM(L1+1)

            UIL = ENRG1(L1,L2) + ENRG(L1+1,M21)

            IF (IL.GT.NTRM(L1)) 
     *         UIL = ENRG1(L1,1) + ENRG(L1+1,M21) - ENRG(L1,M21)

            TMP1 = 1.6022D-12*(UIL+THRTWO*TEV)*EFFION*
     *         (PROBI(L1,M21,L2)*POP(NMT(L1,L2))-
     *          PROB3B(L1,M21,L2)*POP(NMT(L1+1,M21)))
            ELEVLO(NMT(L1,M21)) = ELEVLO(NMT(L1,L2)) + TMP1
            ELOSS(L1) = ELOSS(L1) + TMP1
* radiative recombination losses
            IF (M21.NE.1) CYCLE
            RRLOST = RRLOST + 1.6022D-12*(UIL+THRTWO*TEV)*
     *        PROBRR(L1,L2)*EFFION*POP(NMT(L1+1,1))
          ENDDO

          DO L22 = L2+1,NTOTRM(L1)
            DELE = ENRG(L1,L22)-ENRG(L1,L2)
            TMP1 = DELE*EFFION*1.6022D-12*
     *             (PROBEX(L1,L22,L2)*POP(NMT(L1,L2))-
     *              PROBDX(L1,L2,L22)*POP(NMT(L1,L22)))
            ELEVLO(NMT(L1,L2)) = ELEVLO(NMT(L1,L2)) + TMP1
            ELOSS(L1) = ELOSS(L1) + TMP1
            RLOSS(L1) = RLOSS(L1) + 1.6022D-12*DELE*PRAD(L1,L2,L22)*
     *        POP(NMT(L1,L22))*EFFION
            
          ENDDO

          IF (ITPR(L1,L3).EQ.0) CYCLE

          ISELFN = 1
          NFILE = NFILEV(L1,L3)
          PSTFCT = POPST(NMT(L1,L2))
          IF (PSTFCT.EQ.0.D0) PSTFCT = 1D99

*** write to 'levelspd.dat' and 'levelspp.dat' ***
          WRITE (17,'(2x,1pE14.6E3,$)') 
     *       POP(NMT(L1,L2))*ADEN2Z/DEGN(L1,L2)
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
              IF (CI(L1,L2,L5).LT.-1.D-20) 
     *          WRITE (NFILE,'(2X,1PE14.7,$)') TAUNUL(L1,L5,L2)
            ENDDO
          ENDIF

          WRITE (NFILE,'(1x)')

        ENDDO

        RLOSST = RLOSST + RLOSS(L1)
        ELOSST = ELOSST + ELOSS(L1)

      ENDDO

      WRITE (17,'(1x)')    
      WRITE (18,'(1x)')    
      IF (DABS(TOT-1.D0).GT.1.d-8) PRINT *,' --> TOT != 1!!! <- TOT = ',
     *  TOT
      WRITE (14,318) TEND,(POPT(jy),jy=NSPMIN,NSPMAX) !,TOT
      WRITE (23,319) TEND,(ELOSS(jy),RLOSS(jy),jy=NSPMIN,NSPMAX) !,TOT

***** DEBUG:  Deviation from STEADY STATE    *************
        IF (NDEBUG.EQ.1) THEN
          DO KV = 1,NDIM1
            P13 = 0.D0
            DO KX = 1,NDIM1
              P13 = P13 + AMAT(KV,KX)*POP(KX)
            ENDDO
          ENDDO
          PRINT *,'Deviation from CRE: ',P13
        ENDIF

      ENDDO
*************     End of main DO-loop     ******************
************************************************************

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
***            NION=37                                           ***
317   format (1pE14.7,9(2x,1pE14.6E3),$)
318   format (1pE14.7,100(2x,1pE14.6E3))
319   format (1pE14.7,100(3x,1pE11.3E3,2x))

      CLOSE (88,STATUS='KEEP')
      CLOSE (13,STATUS='KEEP')
      CLOSE (14,STATUS='KEEP')
      CLOSE (23,STATUS='KEEP')

      CALL DENTEMP(POP,NDIM1,ADEN,CHDEN,EDEN,TEV,EDCN,T,
     *             RADIUS,NEXCL,NDDEP,TEV2,PT2)

      CLOSE (11,STATUS='KEEP')
      CLOSE (12,STATUS='KEEP')
      CLOSE (15,STATUS='KEEP')
      
      IF (ISELFN.EQ.0) THEN
        CLOSE (17,STATUS='DELETE')
        CLOSE (18,STATUS='DELETE')
      ELSE
        CLOSE (17,STATUS='KEEP')
        CLOSE (18,STATUS='KEEP')
      ENDIF

      CALL LTE(POPLTE)
      CALL COR(POPCE)
      CALL STEADY(NDIM1,POPST,NMINPOP)
      CALL STEADY(NDIM1,POPST1,NMNPOP1)
      
c --- final output into ltecorst.dat ---

      OPEN (27,FILE='ltecorst.dat')
      WRITE(27,'(2X,"No   Z No ",6X,"Pop",9X,"LTE",7X,"Pop/LTE",
     *  6X,"Corona",5X,"Pop/Cor",5X," CRE  ",5X,"CRE1/CRE",5X,"Pop/CRE",
     *  5X,"CRE/LTE")')

      TOTLTE = 0.D0
      TOTCE  = 0.D0
      TOTST  = 0.D0
      TOT    = 0.D0

      DO KIT=1,NDIM1
        TOTLTE = TOTLTE + POPLTE(NM1(KIT),NM2(KIT))
        TOTCE  = TOTCE + POPCE(NM1(KIT),NM2(KIT))
        TOTST  = TOTST + POPST(KIT)
        TOT    = TOT + POP(KIT)
        
        IF (POPCE(NM1(KIT),NM2(KIT)).EQ.0.D0) THEN
          POPCE1 = 9.999D99                             !just to avoid divide by zero
        ELSE
          POPCE1 = POP(KIT)/POPCE(NM1(KIT),NM2(KIT))
        ENDIF
        
        WRITE(27,'(I4,2H  ,I2.2,1H ,I2.2,1H ,9(2X,1PE10.3))')
     *    KIT,NM1(KIT),NM2(KIT),POP(KIT),POPLTE(NM1(KIT),NM2(KIT)),
     *    POP(KIT)/POPLTE(NM1(KIT),NM2(KIT)),POPCE(NM1(KIT),NM2(KIT)),
     *    POPCE1,POPST(KIT),
     *    POPST1(KIT)/POPST(KIT),POP(KIT)/POPST(KIT),
     *    POPST(KIT)/POPLTE(NM1(KIT),NM2(KIT))
      ENDDO

      WRITE (27,'(/,2X,6HTotal:,4X,2(2X,1PE10.3),2(14X,1PE10.3))') 
     *  TOT,TOTLTE,TOTCE,TOTST
      CLOSE (27,STATUS='KEEP')
       
**** output of the RR and brehmstrahlung continuum spectrum ****

        IF (IFBSPR.EQ.1) THEN
        
          OPEN (27,FILE='fbintens.dat')
          IF (IEFFI.EQ.0) THEN
            EFFION1 = ADEN
          ELSE
            EFFION1 = EDEN/ZMEAN
          ENDIF

          DO KFB1 = 0,IFBPNT
            FBENRG = FBELOW + DFBENR*KFB1
            WRITE (27,'3(5X,E15.8)') FBENRG,FBSPCT(KFB1),
     *       32.D0/3.D0*DSQRT(PI/3.D0)*7.94D-26*2.998D10*DSQRT(RY/TEV)*
     *       ZMEAN**2*EFFION1*EDEN*DEXP(-FBENRG/TEV)*1.602D-12

          ENDDO

          CLOSE (27,STATUS='KEEP')
        
          DEALLOCATE (FBSPCT)

        ENDIF

      RETURN

2244  STOP 'ERROR in QUASI: Write to total.dat -- maybe quota?..'     
      END


******************************************************************


      SUBROUTINE DIFGEAR(T,TEND,NDIM1,POP,TOLSI,FCT,
     *   WORKEAF,NWORK,IFAIL)

******************************************************************
****    Call to NAG subroutine D02EAF
**** output: POP
******************************************************************

      IMPLICIT REAL*8 (A-H,O-Z)
      EXTERNAL FCT,FCTSRC,D02EJY,D02EJX,D02EJW
      DIMENSION WORKEAF(NWORK),POP(NDIM1)
      COMMON /SOURCE/ SRCAMP,TIMEND,ISOURC,ISRCLV
      CHARACTER RELABS*1

      RELABS = 'D'

****    for the sake of speed, the calls are different for
****    source/no-source cases
      IF (ISOURC.EQ.0) THEN
        CALL D02EJF(T,TEND,NDIM1,POP,FCT,D02EJY,TOLSI,RELABS,D02EJX,
     *              D02EJW,WORKEAF,NWORK,IFAIL)
      ELSE
        CALL D02EJF(T,TEND,NDIM1,POP,FCTSRC,D02EJY,TOLSI,RELABS,D02EJX,
     *              D02EJW,WORKEAF,NWORK,IFAIL)
      ENDIF

      RETURN
      END


******************************************************************

       SUBROUTINE LTE(POPLTE)

cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here calculated are the level populations in
****    Local Thermodynamical Equilibrium for Tev and Eden given
**** output: POPLTE
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc


      IMPLICIT REAL*8 (A-H,O-Z)
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     *                   NDIM=600)
      DIMENSION POPLTE(NION,NTRMS),STS(NION)
     * ,NTRM(NION),CI(NION,NTRMS,NTRMS),COEF(NION),NTRM0(NION)
     * , ENRG(NION,NTRMS),DEGN(NION,NTRMS),ENRG1(NION,NTRMS)
     * ,POPT(NION),NI(NION,NTRMS),NATRM(NION),NTOTRM(NION)
      COMMON /NZ/ NUCCH,NZ(NION),NMIN(NION)
      COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /R/ ENRG1,ENRG,DEGN,CI
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS

      RW=6.043D21*TEV32/EDEN
      STS=0.D0
      COEF=0.D0
      POPT=0.D0

      DO K=NSPMIN,NSPMAX
        DO K1=1,NTOTRM(K)
          COEF(K)=COEF(K)+ENRG1(K,K1)*DEGN(K,K1)*DEXP(-ENRG(K,K1)/TEV)
          STS(K)=STS(K)+DEGN(K,K1)*DEXP(-ENRG(K,K1)/TEV)
        ENDDO
      ENDDO

      POPT(NSPMIN)=1.D0

      DO K1=NSPMIN+1,NSPMAX
       POPT(K1)=POPT(K1-1)*STS(K1)/STS(K1-1)*RW*DEXP(-ENRG1(K1-1,1)/TEV)
      ENDDO

      POPLTE(NUCCH+1,1)=POPT(NUCCH+1)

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
          TOT=TOT+POPLTE(L,L1)
        ENDDO
      ENDDO

      POPLTE=POPLTE/TOT
      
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
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     *           NDIM=600)
      DIMENSION PROBEX(NION,NTRMS,NTRMS),PRAD(NION,NTRMS,NTRMS)
     *  ,PROBI(NION,NTRMS,NTRMS),PROBRR(NION,NTRMS),PROBDR(NION,1)
     *  ,PROBDX(NION,NTRMS,NTRMS),NI(NION,NTRMS),NATRM(NION)
      DIMENSION POPCE(NION,NTRMS),RRI(NION,NION),NTOTRM(NION)
      DIMENSION NTRM(NION),CI(NION,NTRMS,NTRMS),R(NION,NTRMS)
      DIMENSION ENRG(NION,NTRMS),DEGN(NION,NTRMS),ENRG1(NION,NTRMS)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NION,NTRMS),NTRM0(NION)
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /NZ/NUCCH,NZ(NION),NMIN(NION)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON/R/ ENRG1,ENRG,DEGN,CI
      COMMON/PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /CE/PRAD,PROBI,PROBEX,PROBRR,PROBDX,PROBDR
      COMMON /DMNSN/NDIM1

      POPCE=0.D0
      PRA=0.D0

      DO K = NSPMIN,NSPMAX-1
        PRR=0.D0

        DO K1 = 2,NTOTRM(K)
          PRR=PRR+PROBRR(K,K1)
          PTOT=0.D0

          DO K2 = 1,K1-1
            PTOT=PTOT + PRAD(K,K2,K1) + PROBDX(K,K2,K1) ! <-- not real CORONA
          ENDDO                                         ! because of DEEXC

          IF (PTOT.EQ.0.D0) THEN
            PRINT *,'> > > CORONA Warning: PTOT = 0 for ZI=',
     *        K,', Level ',K1,' ==>> CORONA failed'
            RETURN
          ENDIF
          R(K,K1)=PROBEX(K,K1,1)/PTOT

        ENDDO

        RRI(K+1,K)=PROBI(K,1,1)/(PRR+PROBRR(K,1)+PROBDR(K,1))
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
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     *           NDIM=600,NPI=1000,NDIM4=NDIM*4)
      DIMENSION ST(NDIM1-1,NDIM1-1)
      DIMENSION POPST(NDIM1),WORK(NDIM4),POPST1(NDIM1-1)
      DIMENSION WORK1(NDIM1,NDIM1),WORK2(NDIM1,NDIM1)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NION,NTRMS)
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /INTEGR/ AMAT(NDIM,NDIM)
      COMMON /TOLER/ TOLII,TOLSI,TOLSM

      NN0=NN
      IKK=0
10    IKK=IKK+1
      POPST=0.d0
      POPST1=0.d0
      ST=0.D0
      ST1=0.D0

      DO K = 1,NN-1
        POPST1(K) = -AMAT(K,NN)
        DO K1 = 1,NN-1
          ST(K,K1) = AMAT(K,K1)
        ENDDO
        DO K1=NN+1,NDIM1
          ST(K,K1-1)= AMAT(K,K1)
        ENDDO
      ENDDO

      DO K=NN+1,NDIM1
        POPST1(K-1)= -AMAT(K,NN)
        DO K1 = 1,NN-1
          ST(K-1,K1) = AMAT(K,K1)
        ENDDO
        DO K1=NN+1,NDIM1
          ST(K-1,K1-1)= AMAT(K,K1)
        ENDDO
      ENDDO

******************
      IFAIL=1
       CALL F04AEF(ST,NDIM1-1,POPST1,NDIM1-1,NDIM1-1,1,POPST,NDIM1,WORK,
     *   WORK1,NDIM1,WORK2,NDIM1,IFAIL)

      IF (IFAIL.NE.0) THEN
        IF (IFAIL.EQ.1) THEN
          IF (IKK.NE.1) THEN
            NN=NN-1
          ELSE
            NN=NDIM1-1
          ENDIF
          IF (NN.EQ.2) GOTO 20   
          GOTO 10  
        ENDIF 
20      PRINT '(''STEADY: On exit from F04AEF IFAIL='',i2,4h !!!)',IFAIL
      ENDIF

      TOT=1.D0

      DO L = 1,NDIM1-1
        L1 = L
        IF(L.GE.NN) L1 = L + 1
        TOT = TOT + POPST(L1)
      ENDDO

      IF(TOT.LE.0.D0) PRINT '('' TOT(STEADY)='',1pd9.2)',TOT

      DO L = 1,NN-1
        AA = POPST(L)/TOT
        POPST(L) = AA
      ENDDO

      DO L = NDIM1,NN+1,-1
        AA = POPST(L-1)/TOT
        POPST(L) = AA
      ENDDO

      POPST(NN)=1.D0/TOT

      TOTP=0
      DO KI=1,NDIM1
        TOTP=TOTP+POPST(KI)
      ENDDO

      POPST=POPST/TOTP

      RETURN
      END


******************************************************************


      SUBROUTINE DENTEMP(POP,NDIM1,ADEN,CHDEN,EDEN,TEV,EDCN,T,
     *                   RADIUS,NEXCL,NDDEP,TEV2,PT2)


**********************************************************
****    Here current Electron Density is calculated   ****
**** output parameters: EDEN, CHDEN, ZMEAN
**********************************************************


      IMPLICIT REAL*8 (A-H,O-Z)
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS
     *          ,NDIM=600,NPI=1000,NDIM4=NDIM*4)
      DIMENSION POP(NDIM1)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NION,NTRMS)
      COMMON /DMTRM/ NM1,NM2,NMT
      COMMON /ZMEAN/ ZMEAN,Z2ION,ELOSST,RLOSST,RRLOST
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /PROUT/ ITPR(NION,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      
      IF (NDIM.LT.NDIM1) STOP 'ERROR in DENTEMP: NDIM << NDIM1!'

      TOT   = 0.D0
      TOTCH = 0.D0
      ZMEAN = 0.D0
      Z2ION = 0.D0
      STDEV = 0.D0

      DO LY=1,NDIM1
        IF(NM1(LY).GT.1) TOTCH = TOTCH + POP(LY)
        ZMEAN = ZMEAN + (NM1(LY)-1)*POP(LY)
        Z2ION = Z2ION + (NM1(LY)-1)*(NM1(LY)-1)*POP(LY)
        TOT   = TOT   + POP(LY)
      ENDDO
      
	DO LY1 = 1,NDIM1
        STDEV = STDEV + (NM1(LY1) - 1 - ZMEAN)**2*POP(LY1)
      ENDDO

      ADEN  = ADEN*TOT
      CHDEN = ADEN*TOTCH/TOT
      ZMEAN = ZMEAN/TOT
      Z2ION = Z2ION*ADEN/TOT
      STDEV = DSQRT(STDEV)/TOT
      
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

      IF (NDEBUG.EQ.3) THEN 
        OPEN (25,FILE='edcn.tmp')
        WRITE (25,*) EDEN
        CLOSE (25, STATUS='KEEP')

        CALL MYSTOP

        OPEN (25,FILE='mccrm.edn')
        READ (25,*) EDCN1
        CLOSE (25)

        EDEN = EDCN1

      ENDIF
**** multicomponent end     

      IF (NDDEP.EQ.3.OR.NDDEP.EQ.5) THEN
        EDEN = EDEN + BP
        BP1  = BP/EDEN
      ELSE
        BP1  = BP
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
      WRITE (15,9755) 
     *  T,TEV,ADEN,EDEN,ZMEAN,STDEV,RADIUS,RLOSST,ELOSST,RRLOST,C2,W2,P2
      WRITE (11,'(A)') '******************************************'
      WRITE (11,9754) T,TEV,ADEN,EDEN,RADIUS
 9754 FORMAT(' Time =',1PE14.7,':TeV =',0PF9.2,':IDen =',1PE12.5,
     *  ':EDen =',1PE20.13,':R =',0PF9.6)
 9755 FORMAT(1PE15.8,2X,0PF9.2,2(2X,1PE11.4),2X,0PF6.3,3X,0PF6.3,1X,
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


      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     * NDIM=600)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NION,NTRMS),NTRM(NION),
     * NATRM(NION),NTOTRM(NION)
     
****  ndim1  is the total number of states ****
****  including aggregate states           ****
      NTOTRM = NTRM + NATRM 
      NDIM1 = 0

      DO I = NSPMIN,NSPMAX
        NDIM1 = NDIM1 + NTOTRM(I)
      ENDDO

**** setting biection between states of total list ****
**** and states for corresponding ion              ****
      NMT=0
      NM1=0
      NM2=0

      DO I=1,NDIM1
        J=0
        NTR=0
30      J=J+1
        NTR=NTR+NTOTRM(J)
        IF(I.GT.NTR) GOTO 30
        NM2(I)=I-NTR+NTOTRM(J)
        NM1(I)=J
        NMT(NM1(I),NM2(I))=I
      ENDDO

      RETURN
      END

************************************************************************

      SUBROUTINE CSOUT(NAGNAG,CIAG)

cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Calculates cross sections or rates (for Diel. Rec. only)    ****
****    and writes them into new files                              ****
**** output parameters: SGM -> files with data
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8(A-H,O-Z)
      EXTERNAL VELEED
      INTEGER ZI,IX
      CHARACTER CDUM,QNMB*13,FNAME*12,QNMB0*13
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     * NDIM=600)
      DIMENSION DEGN(NION,NTRMS),CI(NION,NTRMS,NTRMS),UB(NION,NTRMS)
      DIMENSION ENRG1(NION,NTRMS),NAGNAG(NION),CIAG(NION,NTRMS),EDE(20)
      DIMENSION NI(NION,NTRMS),NATRM(NION),NTOTRM(NION),DUMMY(20)
      DIMENSION A1(NION),B1(NION),C1(NION),KSI(NION,NTRMS)
     * ,KSIN(NION,NTRMS),BSMP(NION,NTRMS,NTRMS,4),NTRM(NION),NTRM0(NION)
      COMMON /PI/ PION(NION),QNMB(NION,NTRMS)
      COMMON /IONIZ/ BSMP,A1,B1,C1,KSI,KSIN
      COMMON /RREC/ RR(NION,NNTRMS,11), EXTRA(NION,NNTRMS)
      COMMON /RRCS/ RXX(11),PH(6,0:5,5),NHYD
      COMMON/R/ ENRG1,UB,DEGN,CI
      COMMON/PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /EXCIT/ XCF(NION,NTRMS,NTRMS,7)
      common /Z/RY,EI,ZI
      COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /NINP/TINI,DT,NAGGOUT,ndt,NCROSS,NDDEP,NDIREC,NMNPP,NOPAC
     * ,NSPECT,NEED
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /IX/ TC,TC32,IX
      COMMON /EXCF/ EXCF(6),NXN
      COMMON /NNION/ ESCAPE(NION,NTRMS,NTRMS),NNION(NION,NATRMS)
      COMMON /IONCOM/ CI3BI,CI3BR
      DIMENSION ENRG0(NION,NTRMS),QNMB0(NION,NTRMS),DEGN0(NION,NTRMS)
     * ,CI0(NION,NTRMS,NTRMS),KSI0(NION,NTRMS),KSIN0(NION,NTRMS)
     * ,BSMP0(NION,NTRMS,NTRMS,4),XCF0(NION,NTRMS,NTRMS,7)
     * ,ITPR0(NION,NTRMS),NI0(NION,NTRMS)

      COMMON /DATA0/ ENRG0,BSMP0,XCF0,DEGN0,CI0,KSI0,KSIN0,ITPR0
     *              ,NI0,QNMB0

      DATA DUMMY/ 1.,5.,10.,20.,30.,50.,70.,100.,150.,200.,300.,
     *   400.,500.,700.,1000.,1250.,1500.,2000.,3000.,5000./
      DATA EDE/ 1.,1.01,1.02,1.05,1.1,1.2,1.3,1.5,1.7,2.,3.,
     *   5.,7.,10.,20.,30.,50.,100.,200.,500./
    
      OPEN (29,FILE='diel_rat.dat')
10    PRINT '('' Please, select the type of cross section:'',/,
     * '' [E]xc/[D]eexc/[I]on/[3]br/[R]rec/Die[L]r/[F]unc/[Q]uit:'',$)'
      READ (*,'(A1)') CDUM

      IF (CDUM.EQ.'Q'.OR.CDUM.EQ.'q') THEN
        IF (CDUM.NE.'L'.AND.CDUM.NE.'l') THEN
          CLOSE (29,STATUS='DELETE')
        ELSE
          CLOSE (29,STATUS='KEEP')
        ENDIF
        RETURN
      ENDIF

      IF(CDUM.EQ.'F'.OR.CDUM.EQ.'f') GOTO 20
      
      PRINT '('' Type Z(spectr):'',$)'
      READ (*,'(i2)') ZI
      IF(CDUM.EQ.'L'.OR.CDUM.EQ.'l') GOTO 20
      
      PRINT '('' Type LOWER state number:'',$)'
      READ (*,'(i3)') IL
      PRINT '('' Type UPPER state number:'',$)'
      READ (*,'(i3)') IU
        
      DELE = DABS ( ENRG0(ZI,IU) - ENRG0(ZI,IL) )
      CIC = CI0(ZI,IU,IL)
      IF(IU.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) CIC = CIAG(ZI,IL)

20    SELECT CASE (CDUM)

****     Excitation cross section
       CASE ('E','e')

        WRITE(FNAME,'(I2.2,2(I3.3),".exc")') ZI,IL,IU
        OPEN(28,FILE=FNAME)
        WRITE (28,'("# Excitation cross section for Z = ",i2,2x,
     *      a13," --> ",a13)') ZI,QNMB0(ZI,IL),QNMB0(ZI,IU)
        IX=0

        DO KX=1,6
          EXCF(KX)=XCF0(ZI,IU,IL,KX)
        ENDDO

        NXN=XCF0(ZI,IU,IL,7)+.01
        IF (IU.EQ.NTRM(ZI).AND.NAGNAG(ZI).EQ.1) NXN=0

        DO KG=1,20
          U = DELE*EDE(KG)
          SGM = SVFX(U)/VELEED(U,0)
          WRITE(28,'(3(3x,1PE11.4))') U,SGM,U/DELE
        ENDDO

****     Deexcitation cross section
       CASE ('D','d')

        WRITE(FNAME,'(I2.2,2(I3.3),".dxc")') ZI,IU,IL
        OPEN(28,FILE=FNAME)
        WRITE (28,'("# Deexcitation cross section for Z = ",i2,2x,
     *      a13," --> ",a13)') ZI,QNMB0(ZI,IU),QNMB0(ZI,IL)

        IX=1
        DO KX=1,6
          EXCF(KX)=XCF0(ZI,IU,IL,KX)
        ENDDO
        NXN=XCF0(ZI,IU,IL,7)+.01

        DO KG=2,20
          U = DELE*(EDE(KG)-1.D0)
          SGM = SVFX(U)/VELEED(U,0)
          WRITE(28,'(3(3x,1PE11.4))') U,SGM,U/DELE
        ENDDO

****     Photorecombination cross section
       CASE ('R','r')

        WRITE(FNAME,'(I2.2,I3.3,"rad.rec")') ZI,IL
        OPEN(28,FILE=FNAME)
        WRITE (28,'(''# Rad. recomb. cross section for Z = '',i2,2x,
     *      a13)') ZI,QNMB(ZI,IL)
        DO KX = 1,11
          RXX(KX)=RR(ZI,IL,KX)
        ENDDO
        EI=ENRG1(ZI,IL)

        DO KG = 2,21
          U=EI*1.D-1*(1.D0*KG-1.D0)
          SGM=SVFRR(U)/VELEED(U,0)
          WRITE(28,'(3(3x,1PE11.4))') U,SGM
        ENDDO

****     Ionization cross section
       CASE ('I','i')

        WRITE(FNAME,'(I2.2,2(I3.3),".ion")') ZI,IL,IU
        OPEN(28,FILE=FNAME)
        WRITE (28,'(''# Ionization cross section for: Z = '',i2,2x,
     *      a13," --> "," Z = ",i2,2x,a13)') ZI,QNMB(ZI,IL),
     *      ZI+1,QNMB(ZI+1,IU)
        UIL=ENRG1(ZI,IL) + UB(ZI+1,IU)
        IF (IL.GT.NTRM(ZI)) UIL=UIL-UB(ZI+1,NNION(ZI,IL-NTRM(ZI)))
        IF (BSMP(ZI,IU,IL,2).LT.1.D-50) THEN
          AA=A1(ZI)
          BB=B1(ZI)
          CC=C1(ZI)
        ELSE
          AA=BSMP(ZI,IU,IL,2)
          BB=BSMP(ZI,IU,IL,3)
          CC=BSMP(ZI,IU,IL,4)
        ENDIF
        KS=KSI(ZI,IL)
        BS=DABS(BSMP(ZI,IU,IL,1))
        IF (BSMP(ZI,IU,IL,1).LT.0.D0) KS=KSIN(ZI,IL)
        CI3BI = 6.51D-14/UIL/UIL*AA*KS*BS
        CI3BR = UIL*DEGN(ZI,IL)*EDEN/DEGN(ZI+1,IU)*1.655D-22/TC32
        IX=0
        DO KG = 1,20
          U=UIL*EDE(KG)
          SGM=SVFI3B(U)/VELEED(U,0)
          IF(KG.EQ.1) U=UIL
          WRITE(28,'(3(3x,1PE11.4))') U,SGM,U/UIL
        ENDDO

       CASE ('3')

        WRITE (FNAME,'(I2.2,2(I3.3),".3br")') ZI,IL,IU
        OPEN  (28,FILE=FNAME)
        WRITE (28,'("# 3-body rec. cross section for: Z = ",i2,2x,
     *      a13," --> "," Z = ",i2,2x,a13)') ZI+1,QNMB(ZI+1,IU),
     *      ZI,QNMB(ZI,IL)
        UIL=ENRG1(ZI,IL) + UB(ZI+1,IU)
        IF (IL.GT.NTRM(ZI)) UIL=UIL-UB(ZI+1,NNION(ZI,IL-NTRM(ZI)))
        IF (BSMP(ZI,IU,IL,2).LT.1.D-50) THEN
          AA=A1(ZI)
          BB=B1(ZI)
          CC=C1(ZI)
        ELSE
          AA=BSMP(ZI,IU,IL,2)
          BB=BSMP(ZI,IU,IL,3)
          CC=BSMP(ZI,IU,IL,4)
        ENDIF
        KS=KSI(ZI,IL)
        BS=DABS(BSMP(ZI,IU,IL,1))
        IF (BSMP(ZI,IU,IL,2).LT.0.D0) KS=KSIN(ZI,IL)
        CI3BI = 6.51D-14/UIL/UIL*AA*KS*BS
        CI3BR = UIL*DEGN(ZI,IL)*EDEN/DEGN(ZI+1,IU)*1.655D-22/TC32
        IX=1
          
        DO KG=1,20
          U=UIL*1.D1/9.D0*(1.D0*KG-1.D0)
          SGM=SVFI3B(U)/VELEED(U,0)
          WRITE(28,'(3(3x,1PE11.4))') U,SGM
        ENDDO

       CASE ('L','l')

        WRITE(FNAME,'(I2.2,".die")') ZI
        OPEN  (28,FILE=FNAME)
        WRITE (28,'(''# Rate of Dielectronic recombination for: Z = '',
     *      i2,2x," --> "," Z = ",i2,2x)') ZI+1,ZI
        TEVIN=TEV  !<--- Saving input value of Temp
          
        DO KG = 1,20
          TEV = DUMMY(KG)
          RATEDR = DIELREC(TEV,IABS(NDIREC)+10)/EDEN
          WRITE(28,'(2(3x,1PE11.4))') TEV,RATEDR
        ENDDO
          
        TEV=TEVIN  !<--- Restoring initial value of Temp

       CASE ('F','f')

        OPEN  (28,FILE='elendist.dat')
        WRITE (28,*) '#Electron energy distribution function'
        IF (BP.LT.1D-10) THEN
          CALL UNIDAT(1000,1d-5,DMAX1(TEV,TEV2)*10,1,28)
        ELSE 
          CALL UNIDAT(1000,1d-5,BLOW,1,28)
          CALL UNIDAT(1000,BLOW,BUPP,1,28)
          CALL UNIDAT(1000,BUPP,BUPP*10,1,28)
        ENDIF
          
      END SELECT
        
      CLOSE (28,STATUS='KEEP')
      GOTO 10
      END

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

      VEL = 5.93D7*DSQRT(U)
      EED = 1.9028317D-8*VEL
      EED = EED*DEXP(-U/TC)/TC32

      IF (PT2.GT.1.D-10) 
     * EED=(1-PT2)*EED+PT2*1.9028317D-8*VEL*DEXP(-U/TEV2)/TEV232

      IF (BP.GT.1.D-10.AND.U.GE.BLOW.AND.U.LE.BUPP)
     * EED=(1-BP)*EED+BP*BHT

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
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS
     *,NDIM=600)
      DIMENSION DEGN(NION,NTRMS),CI(NION,NTRMS,NTRMS),UB(NION,NTRMS)
      DIMENSION ENRG1(NION,NTRMS)
      DIMENSION NI(NION,NTRMS),NTRM(NION),NTRM0(NION),NATRM(NION),
     * NTOTRM(NION)
      COMMON/R/ ENRG1,UB,DEGN,CI
      COMMON/PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      common /Z/RY,EI,ZI
      COMMON /NZ/ NUCCH,NZ(NION),NMIN(NION)
      COMMON /CI/ DELE,CIC,IL,IU
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /MAZZ/ DMAZZ(2:NION,8)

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
        IF(CI(ZI1,K,1).GT.-1.D-6)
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
        AD=4.8D-11*DABS(CI(ZI1,K,1))*AD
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
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     * NDIM=600)
      INTEGER ZI
      COMMON /PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /Z/RY,EI,ZI
      COMMON /BEAM/BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /MLTION/ CONSTMI,MMI
      COMMON /IX/ TC,TC32,IX

      X = U/DELE
      SGM = CONSTMI*DLOG(X)/X**1.4D0
      SGM = SGM*(1.D0-2.D0*DEXP(-.7D0*X))
      IF(SGM.GT.SMX) SGM = SMX
      VEL = 5.93D7*DSQRT(U)
      EED = 1.9028317D-8*VEL
      EED = EED*DEXP(-U/TC)/TC32
      IF(IBP.EQ.1) EED=BHT
      SVFMI=SGM*VEL*EED
      IF (U.LT.DELE) SVFMI=0.D0
      IF(SVFMI.LT.0.D0) THEN
        PRINT  '(''SVFMI IS NEGATIVE for Z='',i4,''; m='',I4)', zi,MMI
        STOP 'ERROR in SVFMI: negative cross section'
      ENDIF 

      RETURN

      END

************************************************************************

      FUNCTION DICAPT(ZI,IU,IL)

******************************************************************
****  Rate of dielectronic capture with account of T2 or beam ****   
******************************************************************

      IMPLICIT REAL*8 (A-H,O-Z)
      INTEGER ZI
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     *           NDIM=600,NPI=1000,NDIM4=NDIM*4)
      DIMENSION A1(NION),B1(NION),C1(NION),KSI(NION,NTRMS)
     * ,KSIN(NION,NTRMS),BSMP(NION,NTRMS,NTRMS,4)
      DIMENSION ENRG(NION,NTRMS),DEGN(NION,NTRMS),CI(NION,NTRMS,NTRMS)
     * ,ENRG1(NION,NTRMS)
      COMMON /IONIZ/ BSMP,A1,B1,C1,KSI,KSIN
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     *              ,TEV232,RADIUS
      COMMON /BEAM/ BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /R/ ENRG1,ENRG,DEGN,CI

      HBAR2P = 4.13567D-15
      AA = HBAR2P*DEGN(ZI,IL)/DEGN(ZI+1,IU)*8.79D-17
      U = ENRG(ZI,IL)-ENRG1(ZI,1) !<--- free electron energy
      VEL = 5.93D7*DSQRT(U)
      AA = AA*13.6058/U*VEL*BSMP(ZI,IU,IL,1)
      EED = 1.9028317D-8*VEL*DEXP(-U/TEV)/TEV32
      IF (PT2.GT.1.D-10) 
     *  EED = (1-PT2)*EED+PT2*1.9028317D-8*VEL*DEXP(-U/TEV2)/TEV232
      IF (BP.GT.1.D-10.AND.U.GE.BLOW.AND.U.LE.BUPP)
     *  EED = (1-BP)*EED+BP*BHT
      DICAPT = AA*EED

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
      EXTERNAL SVFI3B,SVFX,SVFRR,SVFMI
      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     * NDIM=600,NPI=1000,NDIM4=NDIM*4,NDIF=1200,NDIF4=NDIF*4,
     * NWORK1=12*NDIM+NDIM**2+50)
      INTEGER ZI,LAST
      LOGICAL LOGBM
      CHARACTER CMETH*(*),FAULT(4)*8!,EXTSVF*(*)
      DIMENSION YUW(NDIF4),IYUW(NDIF)
      COMMON /TOLER/ TOLII,TOLSI,TOLSM
      COMMON /IX/ TC,TC32,IX
      COMMON /BEAM/ BC,BFW,BP,BP1,BHT,BLOW,BUPP,IBP
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /KSI/AA,BB,CC,UIL,BS,KS,IION
      COMMON /Z/RY,EI,ZI
      COMMON /CI/DELE,CIC,IL,IU
      COMMON /IONCOM/ CI3BI,CI3BR
      COMMON /COMCOE/ COMCOE,CKRAM
      COMMON /PROUT/ ITPR(NION,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG

      DATA FAULT /'Infinite','Finite','2nd-Maxw','Beam'/


10    CONTINUE

      RATES=0.D0
      RATEB=0.D0
      RATE2=0.D0
      RATEM1=0.D0
      RATEM2=0.D0
          
      K=1
      IFAIL=1
      
c      CALL D01AMF(EXTSVF,XUPP,1,1.D-20,TOLII,RATEM1,ERREST
c     *  ,YUW,NDIF4,IYUW,NDIF,IFAIL)
      
c ----- NETLIB ------
      CALL QAGI(EXTSVF,XUPP,1,1.D-20,TOLII,RATEM1,ERREST
     *  ,IFAIL,NDIF,NDIF4,LAST,IYUW,YUW)
      
      IF(IFAIL.NE.0) GOTO 1332
      IF(RATEM1.GT.1d+300) THEN
        PRINT *,'RATEM1 > 1D+300 in ',CMETH,' and IFAIL='
     *             ,IFAIL
        RATEM1=0D0
      ENDIF

      k=2
      IFAIL=1
      RATEM2 = D01AHF(XLOW,XUPP,TOLII,NPTS,RERR,EXTSVF,0,IFAIL)
      IF(IFAIL.NE.0) GOTO 1332

      IF(RATEM2.GT.1d+300) THEN
        PRINT *,'RATEM2 > 1D+300 in ',CMETH,' for zi=',zi,
     *   ' and il=',il
        RATEM2=0D0
      ENDIF

      IF (PT2.GT.1.D-10) THEN
        k=3
        TC=TEV2
        TC32=TEV232
        CI3BR = CI3BR/TEV232*TEV32
        COMCOE = COMCOE/TEV232*TEV32
        IFAIL=1
        XLOW100=DMAX1(XLOW*100,TC*10)
        RATE2 = D01AHF(XLOW,XLOW100,TOLII,NPTS,RERR,EXTSVF,0,IFAIL)
        IF(IFAIL.NE.0) GOTO 1332
        TC=TEV
        TC32=TEV32
        CI3BR = CI3BR/TEV32*TEV232
        COMCOE = COMCOE/TEV32*TEV232
      ENDIF

      IF(LOGBM) GOTO 1331

      k=4
      IBP=1
      IFAIL=1
      RATEB = D01AHF(BLOW,BUPP,TOLII,NPTS,RERR,EXTSVF,0,IFAIL)
      IF(IFAIL.NE.0) GOTO 1332

      IBP=0
1331  RATES = (1.D0-BP1-PT2)*(RATEM1+RATEM2) + BP1*RATEB + PT2*RATE2

      RETURN

**** if there are problems in integrals... ****
1332  CONTINUE
      IF (NDEBUG .EQ. 1) THEN
        PRINT *,' %% IFAIL =',IFAIL,' for ',FAULT(k),' in ',CMETH
        PRINT *,'Z=',ZI,' * IL=',IL,' *  IU=',IU
c      STOP '   Look at subroutine RATES...'
        PRINT *,'  cycling RATES...'
      ENDIF
      XUPP = XUPP*1.1D0            ! rescaling the upper limit for finite
      GOTO 10

      END

*******************************************************

      SUBROUTINE SATSP(MES,fname,ISPCTR,ITOTLN)

****   calculates synthetic spectra with account of optical thickness
****   spectrum = N*A*hv
**** output parameters: SPECTR

      IMPLICIT REAL*8 (A-H,O-Z)
      EXTERNAL VOIGT

      PARAMETER (NION=37,NNTRMS=100,NATRMS=35,NTRMS=NNTRMS+NATRMS,
     * NDIM=600,NPI=1000)

      INTEGER ZI

      CHARACTER*(*) FNAME
      CHARACTER QNMB*13

      DIMENSION NZ(NION),POP(NDIM)
      DIMENSION ENRG(NION,NTRMS),DEGN(NION,NTRMS),CI(NION,NTRMS,NTRMS)
     * ,NI(NION,NTRMS),PION(NION),ENRG1(NION,NTRMS),NTOTRM(NION)
      DIMENSION NTRM(NION),NTRM0(NION),NATRM(NION)
      DIMENSION PROBI(NION,NTRMS,NTRMS),PROBRR(NION,NTRMS)
      DIMENSION PROBEX(NION,NTRMS,NTRMS),PROBDX(NION,NTRMS,NTRMS)
     * ,PRAD(NION,NTRMS,NTRMS),PROBDR(NION,1)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NION,NTRMS),NAGNAG(NION)
      DIMENSION SPECTR(ISPCTR),SPECTR1(ISPCTR),PP(ISPCTR)
     * ,SPLIT(ITOTLN+1,ISPCTR)

      COMMON /NZ/ NUCCH,NZ,NMIN(NION)
      COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /PI/ PION,QNMB(NION,NTRMS)
      COMMON /DMTRM/ NM1,NM2,NMT
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /R/ ENRG1,ENRG,DEGN,CI
      COMMON /CT/ T,TEND
      COMMON /Z/ RY,EI,ZI
      COMMON /CI/ DELE,CIC,IL,IU
      COMMON /DMNSN/ NDIM1
      COMMON /NINP/ TINI,DT,NAGGOUT,Ndt,NCROSS,NDDEP,NDIREC,NMNPP,NOPAC
     * ,NSPECT,NEED
      COMMON /NAG/ NAGGROUT,NAGNAG
      COMMON /CE/ PRAD,PROBI,PROBEX,PROBRR,PROBDX,PROBDR
      COMMON /IX/ TC,TC32,IX
      COMMON /PROUT/ ITPR(NION,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /NNION/ ESCAPE(NION,NTRMS,NTRMS),NNION(NION,NATRMS)
      COMMON /EFFTMP/EFFTMP,EFFRAD,GAMINS,NOSPCT,IPROWD,NEXCL,ILNSPL
      COMMON /INTEGR/ AMAT(NDIM,NDIM)
      COMMON /POP/POP /ZMEAN/ZMEAN,Z2ION,ELOSST,RLOSST,RRLOST

      IF (FNAME.EQ.'') THEN
        OPEN (19,FILE='SPECTR.INP')
      ELSE 
        OPEN (19,FILE=FNAME)
      ENDIF
      
      SPECTR = 0.D0
      SPECTR1 = 0.D0
      
      VELGHT = 2.99792458D10
      PI     = 3.1415926D0
      SQPI   = DSQRT(PI)
      SQPI1  = 1.D0/SQPI
      SQLN2  = DSQRT(DLOG(2.D0))
      INTONL = 0
      
      READ (19,*) AMASS, WLOW, WUPP, NPOINTS

      IF (WLOW.LT.0) THEN 
        INTONL = 1
        WLOW = -WLOW
      ENDIF

      NPOINTS = IABS(NPOINTS)
      DELTA   = (WUPP-WLOW)/(NPOINTS-1)

      COEF0 = 4.9184D-58        ! 2h/c^2/c -- last c comes from v -> lambda
                                ! transformation

      IF(MES.EQ.0) WRITE (26,'(1x,1Pe15.8,$)') T

*****************************************
****    main loop over SPECTR.INP    ****       

      DO              ! actually read until the end of file reached
                      ! or N1=0
        READ (19,*,END=10,ERR=10) N1,NU,NL,PART,WL,EINST
        LN = LN + 1
        IF (N1.EQ.0) EXIT

**** line from the aggregate
        IF (PART .LT. 0.D0) PART = -PART/DEGN(N1,NU)

**** if only intensities are required
        IF (INTONL.EQ.1) THEN
          KQ = (WL-WLOW)/DELTA + 1
          SPECTR(KQ) = POP(NMT(N1,NU))*PART*EINST
          CYCLE
        ENDIF

        NINTGR = 0

        IF (WL.LT.0.D0) THEN
          NINTGR = 1
          WL = -WL
        ELSE
          IF(AMASS.LT.0) CYCLE
        ENDIF

        IF (WL.GT.WUPP.OR.WL.LT.WLOW) CYCLE
        IF (NU.GT.NNTRMS) NU = NU - NNTRMS + NTRM(N1)

        SIG0 = VELGHT/WL*1D8     !!! SIG is frequency, not 1/lambda!

        GAMMA = 3.844D-5 * DSQRT(EFFTMP*TEV/DABS(AMASS)) * SIG0   ! Doppler HWHM

        IF (NOPAC.LT.0) THEN
          GAMMAN = EINST/4/PI          !/1d4               ! natural HWHM
        ELSE
          GAMMAN = (DABS(AMAT(NMT(N1,NU),NMT(N1,NU)))+
     *               DABS(AMAT(NMT(N1,NL),NMT(N1,NL))))/4/PI          !/1d4
        ENDIF

        DAMP = GAMMAN/GAMMA*SQLN2           ! damping constant

        ALP = POP(NMT(N1,NU))/DEGN(N1,NU)*DEGN(N1,NL)/POP(NMT(N1,NL))
        ALP = ALP/(1.D0-ALP)
        EFFION = ADEN
        IF (IABS(NOPAC).EQ.2) EFFION = EDEN/ZMEAN

*** it is important that all these formulas DO NOT have an
*** explicit dependence on the PART2, that is, the fraction of the lower
*** state fine structure in the lower term because the Einstein coefficient
*** already includes this information!
        TAU0 = DSQRT(AMASS/EFFTMP/TEV)*1.34D-12*EFFION*
     *    EINST*1.499D-16*WL*WL*DEGN(N1,NU)*PART/DEGN(N1,NL)*      ! oscillator strength
     *    WL*8.06554*1D-5                                          ! energy**(-1) in eV

c       TAU0 = EINST*1.499D-16*WL*WL*DEGN(N1,NU)*PART/DEGN(N1,NL)*
c     *    SQLN2/GAMMA/SQPI*EFFION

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
          TAU0 = TAU0*RADIUS*EFFRAD
        ELSE
          TAU0 = TAU0*DABS(EFFRAD)
        ENDIF

        WRITE (12,'(3I3,F9.3,1X,a,1PE10.3)') N1,NU,NL,WL,' tau =',TAU0
      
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
        
        SIMPS = 2.D0         ! SIMPS is used to deal with the Simpson formula

        
        VZERO = 1.D0/VOIGT(0.D0,DAMP)
         
        DO K1=KLOW,KUPP

          SIG   = VELGHT*1D8/(WLOW + (K1-1)*DELTA)   ! frequency
          VNU   = DABS((SIG-SIG0)/GAMMA)*SQLN2
          POINT = VOIGT(VNU,DAMP)

          EXPUP = TAU0*POINT

          IF (DABS(EXPUP).GT.1D-3) THEN
            SP0 = COEF0*SIG**5*ALP*(1.D0-DEXP(-EXPUP))
          ELSE
            SP0 = COEF0*SIG**5*ALP*EXPUP*(1.D0-EXPUP*0.5D0)          ! just Tailor
          ENDIF

          SP0 = SP0*1D-8                            !  from cm to Angstroms on wavelength scale
          IF (ILNSPL.EQ.1) THEN 
            SPLIT(LN,K1) = SP0
            SPLIT(ITOTLN+1,K1) = SPLIT(ITOTLN+1,K1)+SP0
          ENDIF
          SPECTR(K1) = SPECTR(K1) + SP0
          IF (NINTGR.EQ.1.AND.MES.EQ.0) 
     *      SPINT = SPINT + 0.33333333D+00*SIMPS*SP0*DELTA      

          SIMPS = 6.D0 - SIMPS           
        ENDDO


        IF (NINTGR.EQ.1.AND.MES.EQ.0) WRITE (26,'(1x,1pe10.3,$)') SPINT
      ENDDO
        
        
10    IF (MES.EQ.0) WRITE (26,*)
      CLOSE (19)

**** instrumental width (convolution)

	IF (GAMINS.GT.1.D-6) THEN
	  WRITE(*,'(A,1PD8.1') 'Instrumental GAUSS width added: ',
     *    GAMINS
	  GAMINS = GAMINS/1.177    ! from FWHM to gauss function
        DO KCONV = 1,NPOINTS
          WLFIX = WLOW+(KCONV-1)*DELTA
          DO KCONV1 = 1,NPOINTS
            WLVAR = WLOW+(KCONV1-1)*DELTA
            SPECTR1(KCONV) = SPECTR1(KCONV) + SPECTR(KCONV1)*DELTA
     *        /GAMINS*SQPI1*DEXP(-(WLFIX-WLVAR)**2/GAMINS/GAMINS)
          ENDDO
        ENDDO
      ELSE IF (GAMINS.LT.-1.D-6) THEN
        GAMINS = - GAMINS
	  WRITE(*,'(A,1PD8.1') 'Instrumental LORENTZ width added: ',
     *    GAMINS
        DO KCONV = 1,NPOINTS
          WLFIX = WLOW+(KCONV-1)*DELTA
          DO KCONV1 = 1,NPOINTS
            WLVAR = WLOW+(KCONV1-1)*DELTA
            SPECTR1(KCONV) = SPECTR1(KCONV) + SPECTR(KCONV1)*DELTA
     *        *GAMINS/2.D0/PI/((WLFIX-WLVAR)**2+GAMINS*GAMINS/4.D0)
          ENDDO
        ENDDO
      ENDIF

	IF (DABS(GAMINS).GT.1.D-6) SPECTR = SPECTR1

      IF (NOSPCT.GT.0) THEN
        DO K=1,NPOINTS
          IF (SPECTR(K).GT.1.D-100) 
     *     WRITE (16,'(1PE14.7,2X,1PE11.4)') 
     *     WLOW+(K-1)*DELTA, SPECTR(K)
        ENDDO
      ENDIF
      
**** output of all line contributions ****
      IF (ILNSPL.EQ.1) THEN
        OPEN (19,FILE='lines.spc')
        DO K = 1,NPOINTS
          WRITE (19,123) WLOW+(K-1)*DELTA,
     *       (SPLIT(LLN,K),LLN=1,ITOTLN+1)
        ENDDO
        CLOSE (19)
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

      REAL*8 FUNCTION UPPLIM(UIL,T)
      IMPLICIT REAL*8(A-H,O-Z)

      IF (UIL.GT.T) THEN
        UPPLIM = 3.D0*UIL+2.D0*T
      ELSE
        UPPLIM = T*5.D0
      ENDIF

      RETURN
      END


ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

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
*  FNAME: file name(s)
*  GAMMA: Doppler width
* GAMMAN: natural width
* GAMINS: instrumental width
* ISPCTR: number of spectrum points
*    KSI: number of equivalent electrons
*   KSIN: number of equivalent electrons in the sub-outer shell
* LOGTDP: true if a problem is time-dependent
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
* PROBDX: electron impact de-excitation probabilities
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
*  Z2ION: sum(Z^2*ionpop)
