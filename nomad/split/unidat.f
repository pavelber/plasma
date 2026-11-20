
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
