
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

       REAL*4 BS1,BS2,BS3,BS4,XOSC,XX(16)

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0,PION

       DIMENSION NZ(NIMIN:NIMAX),NTRM(NIMIN:NIMAX),PION(NIMIN:NIMAX),
     * DEGN0(NIMIN:NIMAX,NTRMS)
     *  ,NI(NIMIN:NIMAX,NTRMS),ENRG(NIMIN:NIMAX,NTRMS),
     * NATRM(NIMIN:NIMAX),
     * DEGN(NIMIN:NIMAX,NTRMS)
     *  ,QNMB(NIMIN:NIMAX,NTRMS),NTRM0(NIMIN:NIMAX),NTOTRM(NIMIN:NIMAX),
     * NI0(NIMIN:NIMAX,NTRMS)
     *  ,ENRG0(NIMIN:NIMAX,NTRMS),QNMB0(NIMIN:NIMAX,NTRMS)
     *  ,ENRG1(NIMIN:NIMAX,NTRMS),CIBM(NIMIN:NIMAX,NTRMS),
     * NHIGHN(NIMIN:NIMAX)
       DIMENSION NMIN(NIMIN:NIMAX)
       DIMENSION A1(NIMIN:NIMAX),B1(NIMIN:NIMAX),C1(NIMIN:NIMAX),
     * KSI(NIMIN:NIMAX,NTRMS),
     *  KSIN(NIMIN:NIMAX,NTRMS)
     * ,KSI0(NIMIN:NIMAX,NTRMS),KSIN0(NIMIN:NIMAX,NTRMS)

       COMMON /COMP/ COMP(NIMIN:NIMAX,NTRMS)
       COMMON /RREC/ 
     * EXTRA(NIMIN:NIMAX,NTRMS),EXTRA0(NIMIN:NIMAX,NTRMS)
       COMMON /NZ/ NUCCH,NZ,NMIN
       COMMON /NAG/ NAGGROUT,NAGNAG(NIMIN:NIMAX)
       COMMON /IONIZ/ A1,B1,C1,KSI,KSIN
       COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
       COMMON /DATA0/ ENRG0,DEGN0,KSI0,KSIN0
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
       COMMON /PLANCK/ PLANCK,TEMPLN
       COMMON /RRNL/ RRNL(20,0:19,6),LRRRJ
       COMMON /HEXC/ EHEAVY,COMCHX,HMASS,ZPROJ,IHEXC,LOPTU,LOPTL
       COMMON /QONLY/ FDEVSS 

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
     *  IHEXC,HMASS,ZPROJ,EHEAVY,FDEVSS
100   FORMAT (A2,3I3,3I1,
     *  5I2,1PD6.0,2I2,2I1,I2,
     *  I3,I2,1PD8.1,3I2,1PD8.1,0P,f4.1,1x,f7.1,
     *  i3,i1,i2,i1,i1,1x,1PD8.1,1PD8.1,0P,F6.1,1PD8.1,
     *  I2,1PD8.1,I2,1PD8.1,F3.1)
**** writing the first (technical) line into inform.dat
      WRITE (12,101) ELEM,NUCCH,NSPMIN,NSPMAX,NEXCL,NDDEP,NCONTL,
     *  NDIREC,NDEBUG,NAGGOUT,NCROSS,NAIOUT,SCL,IPR,IKU,IION,ICOMP,IREC,
     *  NMNPP,NOPAC,RADIUS,NSPECT,ISOURC,ISRCLV,SRCAMP,EFFTMP,EFFRAD,
     *  IPROWD,IADENZ,IFBSPR,NEED,ILNSPL,GAMINS,PLANCK,TEMPLN,CXF,
     *  IHEXC,HMASS,ZPROJ,EHEAVY,FDEVSS
101   FORMAT ('ELEM=',A2,'| NUCCH=',I3,'| NSPMIN=',I3,'| NSPMAX=',I3,/,
     *  ' NEXCL,NDDEP,NCONTL:',3(I1,1x),/,
     *  ' NDIREC,NDEBUG,NAGGOUT,NCROSS,NAIOUT:',5(I2,1x),/,
     *  ' SCL,IPR,IKU,IION,ICOMP,IREC:',1PD6.0,1x,2(I2,1x),2(I1,1x),1x,I2,/,
     *  ' NMNPP,NOPAC,RADIUS,NSPECT,ISOURC,ISRCLV:',I3,I2,1PD8.1,3I2,/,
     *  ' SRCAMP,EFFTMP,EFFRAD:',1PD8.1,1x,0P,f4.1,1x,f7.1,/,
     *  ' IPROWD,IADENZ,IFBSPR,NEED,ILNSPL:',i3,1x,i1,1x,i2,1x,i1,1x,i1,1x,/,
     *  ' GAMINS,PLANCK,TEMPLN,CXF:',1PD8.1,1x,1PD8.1,1x,0P,1x,F6.1,1x,1PD8.1,/,
     *  ' IHEXC,HMASS,ZPROJ,EHEAVY,FDEVSS:',I2,1x,1PD8.1,1x,I2,1x,1PD8.1,1x,F3.1)

**** checking the compiled version
      IF (NSPMIN.LT.NIMIN.OR.NSPMAX.GT.NIMAX) THEN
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
c      IF (NSPECT.EQ.99) NSPZ = 1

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
      NATRM = 0
      NTRM0 = 0

      PRINT '(A)', '+++++++++++++++++++++++++++++'
      DO k = NSPMIN,NSPMAX
      
        READ (20,*,ERR=410) NZ(k),NTRM0(k),NATRM(k),NHIGHN(k),PION(k)
     *    ,LAGGR(k),A1(k),B1(k),C1(k)
        PRINT '(A,I2,A,I5,A,I5)','Z=',NZ(K),' NTRM0=',NTRM0(k),' NATRM=',NATRM(k)
        IF (NATRM(k).GT.NATRMS) THEN
          PRINT '(I5,A,I5,A,I2)',NATRM(k),' > ',NATRMS,' for Z=',k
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
            IF (J1.EQ.1) EXTRA0(NZC,1) = DABS(CXF)*1.D-15*NZC      ! CTMC z*1e-15 cross section
          ENDIF

          IF (DABS(EXTRA0(NZC,J1)).GT.1D-50) 
     *      PRINT '(a,i2,a,i5,a,1P,E10.3)',
     *      '    ===>>> Attention: EXTRA processes added for z = ',
     *      NZC,'   No =',J1,'   Rate =',EXTRA0(NZC,J1)

 
          IF (KSI0(NZC,J1).EQ.0) KSI0(NZC,J1)=1
          IF (IDEGN.LT.0) 
     *      STOP 'ERROR: Please check the statistical weights...'
          DEGN0(NZC,J1)=IDEGN
          WRITE (QNMB0(NZC,J1),201) CC6,KSIN0(NZC,J1),NI0(NZC,J1),LOUT,
     *      KSI0(NZC,J1),QN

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
       IF(NATRM(NZC).EQ.0) CYCLE
       READ (20,*)
       DO 176 J2=NNTRMS+1,NNTRMS+NATRM(NZC)
         IF (NAIOUT.EQ.1) THEN 
           READ (20,*)
           CYCLE
         ENDIF
         READ (20,200,err=276) CC6,KSIN0(NZC,J2),NI0(NZC,J2),LOUT,
     *     KSI0(NZC,J2),QN,IDEGN,ENRG0(NZC,J2),ITPR(NZC,J2),
     *     COMP(NZC,J2),EXTRA0(NZC,J2)

        IF(ENRG0(NZC,J2).LT.PION(NZC)) THEN
          PRINT*," +++ Energy for AI state ",NZC,J2," larger than ionization potential"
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

200   FORMAT(1X,A2,2I2,A1,I2,A6,1X,I6,F13.5,1X,I1,2D9.2)
c200   FORMAT(1X,A2,2I2,A1,I2,1X,A5,1X,I5,F14.5,1X,I1,2D9.2)
201   FORMAT(A2,I1,I2,A1,I1,1X,A6)
c201   FORMAT(A2,I1,1X,I1,A1,I1,1X,A5)
202   FORMAT(I2,A1,1X,I2,A1,F3.1)

****************************************************************
**** reading coll/osc strengths from 'EXCIT.INP' ****

      INQUIRE(FILE='excit.bin',EXIST=FILEEX)
      IF (FILEEX) GOTO 1324
      OPEN (36,FILE='excit.bin',FORM='UNFORMATTED')
      OPEN (35,FILE='EXCIT.INP',ERR=500)
      READ (35,*)
      READ (35,*)
1235  READ (35,*,END=1234,ERR=1029) 
     *  NRZ,NRL,NRU,XX(7),(XX(J),J=1,6),XOSC
c        print*,nrz,NTRM0(NRZ),nrl,nru

      IF (NRZ.GT.NSPMAX.OR.NRZ.LT.NSPMIN) GOTO 1235
      IF (NRL.GT.NTRM0(NRZ).OR.NRU.GT.NTRM0(NRZ).
     *    OR.NRL.LT.(-NATRM(NRZ)).OR.NRU.LT.(-NATRM(NRZ))) GOTO 1235

*** new enumeration for autoionizing states
c      IF (NRL.LT.0) NRL = NNTRMS - NRL
c      IF (NRU.LT.0) NRU = NNTRMS - NRU

      WRITE (36,ERR=511) NRZ,NRL,NRU,(XX(J),J=1,7),XOSC

      GOTO 1235

 1234 CONTINUE
      CLOSE(35)
      CLOSE(36)

 1324 CONTINUE

****************************************************************
**** reading photoionization cross sections from 'RREC.INP' ****

      INQUIRE(FILE='rrec.bin',EXIST=FILEEX)
      IF(FILEEX) GOTO 1436
      OPEN (38,FILE='rrec.bin',FORM='UNFORMATTED')

      OPEN (35,FILE='RREC.INP',ERR=800)
      DO
        READ (35,*,END=1334,ERR=800) NRZ,NRL,NRU,(XX(J),J=1,5)
        IF (NRZ.GE.NSPMAX.OR.NRZ.LT.NSPMIN) CYCLE
c        IF (NRL.GT.NTRM0(NRZ).OR.NRL.LT.-NATRM(NRZ)) CYCLE
c        IF (NRU.GT.NTRM0(NRZ+1).OR.NRU.LT.-NATRM(NRZ)) CYCLE
c        print*,nrz,nrl,nru

        WRITE(38,ERR=811) NRZ,NRL,NRU,(XX(J),J=1,5)

      ENDDO
1334  CLOSE(35)
      CLOSE(38)

1436  CONTINUE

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

c        PRINT *, '=== Adding laser pumping '

        OPEN (35,FILE='LASER.INP',ERR=950)

        JI = 1
1447    READ (35,*,END=1446) (ALASER(JI,JK),JK=0,8)
c --- converting eV to wavelengths (negative entry, FWHM is relative)
        IF (ALASER(JI,5).LT.0) THEN
          ALASER(JI,5) = 1D8/8065.5442/DABS(ALASER(JI,5))
          ALASER(JI,6) = ALASER(JI,5) * ALASER(JI,6)
        ENDIF
        JI = JI + 1
        GOTO 1447

1446    CLOSE (35)
        NLASTR = JI - 1
        IF (JI.EQ.1) LASER = .FALSE. ! no transitions in file LASER.INP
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
      IF (FILEEX) GOTO 1213
      OPEN (37,FILE='bcfp.bin',FORM='UNFORMATTED',ERR=610)

      OPEN (35,FILE='BCFP.INP',ERR=600)
      READ (35,*)
      READ (35,*)

      DO
        READ (35,*,END=1312,ERR=600) NRZ,NRL,NRZ1,NRU,BS1,BS2,BS3,BS4

        IF((NRZ1-NRZ).NE.1) 
     *    STOP 'ERROR in READIN: Check ion charges in BCFP.INP'
        IF (NRZ.GE.NSPMAX.OR.NRZ.LT.NSPMIN) CYCLE

        IF (NRL.LT.(-NATRM(NRZ)).OR.NRU.LT.(-NATRM(NRZ1))) CYCLE

        WRITE(37) NRZ,NRL,NRU,BS1,BS2,BS3,BS4

c ---- if ionization, then bs2+bs3+bs4 > 0; find the ionization limit of AI state
        IF (NRL.LT.0.AND.ABS(BS2)+ABS(BS3)+ABS(BS4).GT.1.D-20) THEN
          IF (NNION(NRZ,-NRL).EQ.0) NNION(NRZ,-NRL)=NRU
        ENDIF
          
      END DO

1312  CLOSE (35)
      CLOSE (37)

1213  CONTINUE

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

        DO K13=NTRM0(K11)+1,NTRM0(K11)+NATRM(K11)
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
 600  STOP 'ERROR in READIN: when opening BSFP.INP'
 610  STOP 'ERROR in READIN: when opening bsfp.bin'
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
1029  PRINT *,'Error in EXCIT.INP: ',NC3,NC1,NC2
      STOP 

      END
