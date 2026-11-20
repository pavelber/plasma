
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
      CHARACTER QNMB*14

      REAL*4 DEGN,CIBM,DEGN0,PION
c      REAL*4 PROBRR,PROBEX,PRAD,PROBDR,PICOR

      DIMENSION NZ(NIMIN:NIMAX),POP(NDIM),ENEAR(NIMIN:NIMAX,NTRMS)
      DIMENSION ENRG(NIMIN:NIMAX,NTRMS),DEGN(NIMIN:NIMAX,NTRMS),
     * CIBM(NIMIN:NIMAX,NTRMS)
     * ,NI(NIMIN:NIMAX,NTRMS),PION(NIMIN:NIMAX),
     * ENRG1(NIMIN:NIMAX,NTRMS),
     * NTOTRM(NIMIN:NIMAX)
      DIMENSION NTRM(NIMIN:NIMAX),NTRM0(NIMIN:NIMAX),NATRM(NIMIN:NIMAX)
      DIMENSION PICOR(NIMIN:NIMAX),
     * PROBRR(NIMIN:NIMAX,NTRMS,NTRMS)
      DIMENSION PROBEX(NIMIN:NIMAX,NTRMS,NTRMS)
     * ,PRAD(NIMIN:NIMAX,NTRMS*(NTRMS-1)/2),PROBDR(NIMIN:NIMAX,1)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS),
     * NAGNAG(NIMIN:NIMAX)
      DIMENSION SPECTR(ISPCTR),SPECTR1(ISPCTR),PP(ISPCTR)

      DIMENSION SPLIT(:,:),SPECZ(:,:)
      ALLOCATABLE SPLIT,SPECZ

      COMMON /NZ/ NUCCH,NZ,NMIN(NIMIN:NIMAX)
      COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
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
      COMMON /CE/ PRAD,PICOR,PROBEX,PROBRR,PROBDR
      COMMON /IX/ TC,TC32,IX
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG
      COMMON /NNION/NNION(NIMIN:NIMAX,NATRMS)
      COMMON /EFFTMP/EFFTMP,EFFRAD,GAMINS,NOSPCT,IPROWD,NEXCL,ILNSPL
      COMMON /INTEGR/ AMAT(NDIM,NDIM)
      COMMON /POP/POP /ZMEAN/ZMEAN,Z2MEAN,Z2ION,ELOSST,RLOSST,RRLOST
      COMMON /ENEAR/ ENEAR
      COMMON /COMP/ POPLTE(NIMIN:NIMAX,NTRMS)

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
      
! allocate arrays for spectra

      IF (ILNSPL.EQ.1) THEN
        ALLOCATE(SPLIT(ITOTLN+1,ISPCTR),STAT=IFLAG)
        CALL CHALL('SPLIT',IFLAG)
        SPLIT = 0.D0
      ENDIF

      IF (NSPZ.EQ.1) THEN
        ALLOCATE(SPECZ(NIMIN:NIMAX,ISPCTR),STAT=IFLAG)
        CALL CHALL('SPECZ',IFLAG)
        SPECZ  = 0.D0
      ENDIF


c ---- start working with the input file ---

      READ (19,*) AMASS, WLOW, WUPP, NPOINTS

      IF (WLOW.LT.0) THEN 
        INTONL = 1
        WLOW = -WLOW
      ENDIF

      NPOINTS = IABS(NPOINTS)
      DELTA   = (WUPP-WLOW)/(NPOINTS-1)

      COEF0 = 4.9184D-58        ! 2h/c^2/c -- last c comes from v -> lambda
                                ! transformation


      INQUIRE (UNIT=26,OPENED=LOPEN)
      IF(LOPEN.AND.MES.EQ.0) WRITE (26,'(1x,1Pe16.8,$)') T
      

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

        IF (NU.GT.NTOTRM(N1)) CYCLE
        IF (NL.GT.NTOTRM(N1)) CYCLE
        IF (NU.GT.NTRM(N1).AND.NU.LE.NTRM0(N1)) CYCLE
        IF (NL.GT.NTRM(N1).AND.NL.LE.NTRM0(N1)) CYCLE
        IF (NU.LT.0) NU = NTRM0(N1) - NU
        IF (NL.LT.0) NL = NTRM0(N1) - NL
        IF (NU.GT.NTRM0(N1)) NU = NU - NTRM0(N1) + NTRM(N1)
        IF (NL.GT.NTRM0(N1)) NL = NL - NTRM0(N1) + NTRM(N1)

        LN = LN + 1
        IF (N1.EQ.0) EXIT

**** line from the aggregate
        IF (PART .LT. 0.D0) PART = -PART/DEGN(N1,NU)

**** if only intensities are required
        IF (INTONL.EQ.1) THEN
          KQ = IDINT((WL-WLOW)/DELTA) + 1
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

        SIG0 = VELGHT/WL*1D8     !!! SIG is frequency, not 1/lambda!

        GAMMA = 3.844D-5 * DSQRT(EFFTMP*TEV/DABS(AMASS)) * SIG0   ! Doppler HWHM

        IF (NOPAC.LT.0) THEN
          GAMMAN = EINST          !/1d4               ! natural HWHM
        ELSE
c          print*,N1,NU,NL
          GAMMAN = DMIN1(
     *              (DABS(AMAT(NMT(N1,NU),NMT(N1,NU)))+
     *               DABS(AMAT(NMT(N1,NL),NMT(N1,NL)))),
     *               DMIN1(ENEAR(N1,NU),ENEAR(N1,NL)))
c	    print*,(DABS(AMAT(NMT(N1,NU),NMT(N1,NU)))+
c     *               DABS(AMAT(NMT(N1,NL),NMT(N1,NL)))),DMIN1(ENEAR(N1,NU),ENEAR(N1,NL))
        ENDIF

		GAMMAN = GAMMAN/4.D0/PI
		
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

        IF (TAU0.GT.0.1D0) WRITE (12,'(I3,2I7,F9.3,1X,a,1PE10.3)') 
     *   N1,NU,NL,WL,' tau =',TAU0 * VOIGT(0.D0,DAMP)
      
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
        
        CEALP = COEF0*ALP
         
        DO K1=KLOW,KUPP

          SIG   = VELGHT*1D8/(WLOW + (K1-1)*DELTA)   ! frequency
          VNU   = DABS((SIG-SIG0)/GAMMA)*SQLN2
          POINT = VOIGT(VNU,DAMP)

          EXPUP = TAU0*POINT

          IF (DABS(EXPUP).GT.1D-3) THEN
            SP0 = CEALP*SIG**5*(1.D0-DEXP(-EXPUP))
          ELSE
            SP0 = CEALP*SIG**5*EXPUP*(1.D0-EXPUP*0.5D0)          ! just Tailor
          ENDIF

          SP0 = SP0*1D-8                            !  from cm to Angstroms on wavelength scale
          IF (ILNSPL.EQ.1) THEN 
            SPLIT(LN,K1) = SP0
            SPLIT(ITOTLN+1,K1) = SPLIT(ITOTLN+1,K1)+SP0
          ENDIF
          SPECTR(K1) = SPECTR(K1) + SP0

c --- for a particulat Z          
          IF (NSPZ.EQ.1) SPECZ(N1,K1) = SPECZ(N1,K1) + SP0
          
          IF (NINTGR.EQ.1.AND.MES.EQ.0) 
     *      SPINT = SPINT + 0.33333333D+00*SIMPS*SP0*DELTA      

          SIMPS = 6.D0 - SIMPS           
        ENDDO


        IF (LOPEN.AND.NINTGR.EQ.1.AND.MES.EQ.0) 
     *    WRITE (26,'(1x,1pe11.3,$)') SPINT
      ENDDO
        
        
10    IF (LOPEN.AND.NINTGR.EQ.1.AND.MES.EQ.0) WRITE (26,*)
      CLOSE (19)

**** instrumental width (convolution)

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
      ENDIF

      IF (DABS(GAMINS).GT.1.D-6) SPECTR = SPECTR1

      IF (NOSPCT.GT.0) THEN
        DO K=1,NPOINTS
          IF (SPECTR(K).GT.1.D-100) THEN
           WLCUR =  WLOW+(K-1)*DELTA
           WRITE (16,'(1PE15.8,2X,1PE11.4E3)') WLCUR, SPECTR(K)
           WRITE (17,'(1PE15.8,2X,1PE11.4E3)') 12398.4194D0/WLCUR, 
     *       SPECTR(K)*WLCUR*WLCUR/12398.4194D0*4.D0*PI/2.D0/RADIUS
          ENDIF
        ENDDO
        
        IF (NSPZ.EQ.1) THEN
        
          DO KZ = NIMIN,NIMAX
            WRITE (16,*)
            WRITE (16,'(A5,I2)') '# Z =',KZ
            WRITE (17,*)
            WRITE (17,'(A5,I2)') '# Z =',KZ
            DO KZ1=1,NPOINTS
             IF (SPECZ(KZ,KZ1).GT.1.D-100) THEN
c  -------- print lambda, int(lamb), energy[eV], int(enrg)              
              WLCUR =  WLOW+(KZ1-1)*DELTA
              WRITE (16,'(1PE15.8,2X,1PE11.4E3)') WLCUR, SPECZ(KZ,KZ1)
              WRITE (17,'(1PE15.8,2X,1PE11.4E3)') 12398.4194D0/WLCUR, 
     *          SPECZ(KZ,KZ1)*WLCUR*WLCUR/12398.4194D0*4.D0*PI/2.D0/RADIUS
             ENDIF
            ENDDO
          ENDDO
          
          DEALLOCATE(SPECZ,STAT=IFLAG)
          CALL CHDALL('SPECZ',IFLAG)
        
        ENDIF

      ENDIF
      
**** output of all line contributions ****
      IF (ILNSPL.EQ.1) THEN
        OPEN (19,FILE='lines.spc')
        DO K = 1,NPOINTS
          WRITE (19,123) WLOW+(K-1)*DELTA,
     *       (SPLIT(LLN,K),LLN=1,ITOTLN+1)
        ENDDO
        CLOSE (19)
        DEALLOCATE(SPLIT,STAT=IFLAG)
        CALL CHDALL('SPLIT',IFLAG)
      ENDIF
123   FORMAT (1PE14.7,4X,1000(1PE13.4))

      RETURN
      END
