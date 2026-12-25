! code4_procs.f90: input, line list, hv grid, output spectra, atomic kinetics, Stark
! widths, scenario (port of Code4.for to free form; EmiAbso, EffSpIn, Ws: code4_rad.f90)
      SUBROUTINE OpenFiles()
      use mo1co4, La_state=>La
      use co4_util
      implicit none
      integer La, k7, k, j, iv, i, itR

      open(12, file= 'Params0.inp')
      open(13, file= 'Params1.inp')
      open(14, file= 'Params2.inp')

      open(111,file= 'QSsFe.inp')  ! Fe
      open(112,file= 'ExcFe.inp')
      open(113,file= 'InzFe.inp')
      open(114,file= 'AIwFe.inp')

      open(211,file= 'QSsCr.inp')  ! Cr
      open(212,file= 'ExcCr.inp')
      open(213,file= 'InzCr.inp')
      open(214,file= 'AIwCr.inp')

      open(311,file= 'QSsNi.inp')  ! Ni
      open(312,file= 'ExcNi.inp')
      open(313,file= 'InzNi.inp')
      open(314,file= 'AIwNi.inp')

      open(411,file= 'QSsMn.inp')  ! Mn
      open(412,file= 'ExcMn.inp')
      open(413,file= 'InzMn.inp')
      open(414,file= 'AIwMn.inp')

      open(31, file= 'CoreInfo.dat')
      open(32, file= 'HaloInfo.dat')
      do La= 1, LaMx
         write(30+La,'(a150)')  'tiSec       Rmm    TeKeV  TDkeV    Dene&
     &       Zbar       Z1       Z2     Z3     Z4      ni1        ni2&
     &    ni3       ni4     bp    bcKeV   bwKeV'
      enddo

      open(46, file='CoreLineInfo.dat')
      open(47, file='HaloLineInfo.dat')
      do k7= 1, LaMx
        write(45+k7,'(a118)') 'Info on FWHM [eV] of spectral lines.   No&
     &te: "Baranger" =0 means that upper level is cut by the lowering of&
     & continuum.'
        write(45+k7,'(/a117)') 'hvCkeV elem SpS   Lambda(A)       Upper&
     &            Lower       Gauss   Baranger  Lorentz   Voigt   PopUpp&
     &er   flu'
      enddo

      open(49, file= 'Contacts.dat')
      open(61, file= 'EffSpIns.dat')  ! It displays [kW/KeV/sr/cm2] in each zone at t = "tiInf"

      open(116, file= 'ZPopsCore.dat')  ! population(t) of all ionization stages in Core
      open(117, file= 'ZPopsHalo.dat')  !                                           Halo
      do La= 1, LaMx
         write(115+La,'(/a73/)') 'Element number 1. Distribution of ions&
     & over ionization stages'
         write(115+La,'(a85)')         'tfSec     TeKeV    Dene     Den1&
     &     Be-like   Li-like   He-like    H-like    Nuclei'
      enddo

      open(181, file= 'Frames.dat')  ! Specific yield [kJ/keV/sr] gained during each frame and during entier computation.
!                                       Spectral response of spectrometer_1 [arb.u.].  Spectrograms (spectral yield * response) [arb.u]
      write(181,'(a216)') 'hvKeV      YieFr1     YieFr2     YieFr3     Y&
     &ieFr4     YieFr5     YieFr6     YieFr7     YieFr8    tIntegY    Re&
     &sponse   spectr1    spectr2	 spectr3    spectr4    spectr5    spec&
     &tr6    spectr7    spectr8    SpectrY'

      open(185, file= 'Image1.dat')  ! 1 frame by 1st camera at ti = tiInf
      open(186, file= 'Image2.dat')  ! 1 frame by 2nd camera at ti = tiInf
      do k = 1, imgs  ! all imaging cameras
         write(184+k,'(a16)') 'rMCM    Image'  ! norm to 1 at r=0
      enddo

      open(187, file= 'PowDet1.dat')  ! [TW] and [arb.u.] t-dependent signal of Power Detector #1.  (former PCDs)
      open(188, file= 'PowDet2.dat')  ! [TW[ and [arb.u.] t-dependent signal of Power Detector #2
      open(189, file= 'PowDet3.dat')  ! [TW] and [arb.u.] t-dependent signal of Power Detector #3
      do k = 1, 3
         write(186+k,'(a37)') 'tiSec       PowTWpSr   SignalArbU'
      enddo

      open(201, file= 'InpResp1.inp')  ! on hv array of this file, spectral response of 1st spectrometer (full power from plasma: "Frames.dat")
      open(202, file= 'InpResp2.inp')  ! on hv array of this file, spectral response of spectrometers on 1st "diagnostic" LoS, file "diFrames1.dat")
      open(203, file= 'InpResp3.inp')  ! on hv array of this file, spectral response of spectrometers on 2nd "diagnostic" LoS, file "diFrames2.dat")
      open(204, file= 'InpResp4.inp')  ! on hv array of this file, spectral response of spectrometers on 3th "diagnostic" LoS, file "diFrames3.dat")
      open(205, file= 'InpResp5.inp')  ! on hv array of this file, spectral response of camera which takes frames in 1st spectral interval. File "Images1.dat"
      open(206, file= 'InpResp6.inp')  ! on hv array of this file, spectral response of camera which takes frames in 2nd spectral interval. File "Images2.dat"
      open(207, file= 'InpResp7.inp')  ! on hv array of this file, spectral response of Power Detector #1. Used for "PowerDet1.dat"
      open(208, file= 'InpResp8.inp')  ! on hv array of this file, spectral response of Power Detector #2. Used for "PowerDet2.dat"
      open(209, file= 'InpResp9.inp')  ! on hv array of this file, spectral response of Power Detector #3. Used for "PowerDet3.dat"

      do j = 1, mDet  ! all detectors
         read(200+j,'(a10)') title
         do iv = 1, npInpRes(j)
            read(200+j,*) hvRes(iv,j), InRes(iv,j)  ! input points of photon energy and response of j-th detector in this point
         enddo
         close(200+j)
      enddo

      open(341, file= 'Happened.dat')

      open(401, file= 'CoreEmiAbso.dat')  ! Emi and Abso details in Core
      open(402, file= 'HaloEmiAbso.dat')  ! Emi and Abso details in Halo

      open(541, file='PIR_Core.dat')
      open(542, file='PIR_Halo.dat')

      open(102,file='K13cyPap.inp')  !  for reading fK13(H/D,tauR): 35 H/D lines x 40 k*R columns
      read(102,*) empty  !  title line
      do i= 1, nHDpo  !  loop over 35 'H/D' lines
          read(102,*) HtoD(i), &  ! our HH/(2.*R1)
     &        fK13(i, 1), fK13(i, 2), fK13(i, 3), fK13(i, 4), fK13(i, 5), &  ! 40 columns K13(H/D,tauR) for 40 values of tauR== k'*R
     &        fK13(i, 6), fK13(i, 7), fK13(i, 8), fK13(i, 9), fK13(i,10), &
     &        fK13(i,11), fK13(i,12), fK13(i,13), fK13(i,14), fK13(i,15), &
     &        fK13(i,16), fK13(i,17), fK13(i,18), fK13(i,19), fK13(i,20), &
     &        fK13(i,21), fK13(i,22), fK13(i,23), fK13(i,24), fK13(i,25), &
     &        fK13(i,26), fK13(i,27), fK13(i,28), fK13(i,29), fK13(i,30), &
     &        fK13(i,31), fK13(i,32), fK13(i,33), fK13(i,34), fK13(i,35), &
     &        fK13(i,36), fK13(i,37), fK13(i,38), fK13(i,39), fK13(i,40)
      enddo
      close(102)

      do itR = 1, nTARpo  !  do-loop over 40 tabulated values of "tauR" == k'*R. namely,
         tauR(itR)= 0.0005*1.5**(itR-1)  !  tauR(itR)= 0.0005, 0.0005*1.5,.., 0.0005*1.5^(itR-1), ., 3685.7774
      enddo

      Return
      END SUBROUTINE ! "OpenFiles"


      SUBROUTINE Intro()  ! Read input files, print list of ELs (non-AI and AI), provide ELs p.q.n., A coefs and initial POPs; print this info in "Comment.dat"
      use mo1co4, nX_state=>nX, La_state=>La
      use co4_util
      implicit none
      integer nX, i, j, k, k1, kL, kU, kf, La
      real(8) DE, ww
      character*1 po1  ! for conversion of EL name symbols (1 position) in p.q.n., Lorb, ...
      integer char2int  ! symbol-to-integer convertor function
      integer iniQS, nSS, mth, LL, LU, ki, &
     &         iSS1, iQS1, iSS2, iQS2,  nFi
      real(8) fw, AIw, trEn, Axw, Bxw, Cxw, Dxw, Exw, Fxw,Gxw, Hxw, &
     &         thre, mePh

      read(12,*) FSS(1), FSS(2), FSS(3), FSS(4)  ! "FSS" is # of 1st (less ionized) SpS of Fe, Cr, Ni, Mn in DaBa
      read(12,*) HSS(1), HSS(2), HSS(3), HSS(4)  ! "HSS" is # of H-like SpS of Fe, Cr, Ni, Mn in DaBa
      read(12,*) Nnu(1), Nnu(2), Nnu(3), Nnu(4)  ! "Nnu" is serial numbers of nuclei in files "QSs....inp";
      read(12,*) NST(1), NST(2), NST(3), NST(4)  ! "NST" is the number of ELs in DaBa of each element (XE)
      read(12,'(a9)') empty  !  separating line

      do nX= 1, nXE  ! Fe, Cr, Ni, Mn
         if(Nnu(nX).gt.200) then
            write(*,'(/a10, i2, a55)') 'nX =', nX, &
     &            'has Nnu > 200. Change -200 to -... in DaBa & Intro'
            STOP 'Nnu > 200'
         endif
      enddo

      kAI1= 0  ! array "kAI1(HSS,nX)"
!***************************************************   Read all files "QSs...inp" *************
      do nX= 1, nXE  ! Fe, Cr, Ni, Mn
        nFi= 11+100*nX  ! # of file  "QSs....inp"
        read(nFi,'(a9)') empty  ! 1st line of header
        read(nFi,'(a9)') empty  ! 2nd line of header
!          write(*,'(a2)') '  ' ! separate XEs in print on display    !@#$%*****************

        nuGS(FSS(nX),nX)= 1  ! GS of 1st included SpS of nX is the 1st EL of nX
        do i= FSS(nX), HSS(nX)  ! all SpSs of nX, except NUCL
          read(nFi,*) nSS, nuQS(i,nX), nuAS(i,nX), PI(i,nX)
!                 write(*,'(/a30, 3i5, f11.3)') 'nX, FSS, HSS, PI=',
!     +                                          nX, FSS(nX), HSS(nX), PI(i,nX)
          if(nSS.ne.i) then
             write(*,'(a30, 2i3)') 'Inconsistency for XE#, SS=', nX, nSS
             write(*,'(a30, 2i3)') 'i, FSS(nX)=', i, FSS(nX)
             write(*,'(a50)')      'Re-Compile mo1co4.for'
      	   STOP 'this is the inconsistency #1'
          endif
          if(i.gt.FSS(nX)) nuGS(i,nX)= nuGS(i-1,nX)+ nuQS(i-1,nX)  ! serial # of GS on the list of ELs

          if(nuAS(i,nX).gt.0) then
            if(kAI1(i-1,nX).eq.0) kAI1(i,nX)= Nnu(nX) +1  ! 1st AI EL has # = nucl# +1
            if(kAI1(i-1,nX).gt.0) kAI1(i,nX)= kAI1(i-1,nX) +nuAS(i-1,nX)  ! EL# of the 1st  AI EL of SpS=i
            kAI2(i,nX)= kAI1(i,nX) + nuAS(i,nX) -1  ! EL# of the last AI EL of SpS=i
            LastAI(nX)= kAI2(i,nX)
          endif
!	        write(*,'(a42,9i5)')'nX SpS Nnu FSS, HSS nuAS nuGS kAI1 kAI2',
!     +            nX, i, Nnu(nX), FSS(nX), HSS(nX), nuAS(i,nX), nuGS(i,nX),
!     +                              kAI1(i,nX), kAI2(i,nX)                     !@#$%**************************************
        enddo  ! i, here SpS
        nuGS(HSS(nX)+1,nX)= nuGS(HSS(nX),nX)+ nuQS(HSS(nX),nX)  ! nucl
        if(nuGS(HSS(nX)+1, nX) .ne. Nnu(nX)) STOP 'Inconsistency #2'

        read(nFi,'(a9)') empty  ! separation line
        Count = 0  ! This integer counts lines during reading QSs...inp files
!Continue reading "QSs...inp".  Read non-AI ELs and prescribe SpS of each EL: "kiSS(EL#,nX)"
  2     read(nFi,*) j  ! SpS
        do k= nuGS(j,nX), nuGS(j+1,nX)-1  ! all non-AI ELs of "j"
          read(nFi,'(a9, f4.0, 2f11.3, 2i5)') QSname(k,nX), g0(k,nX), &
     &                              E(k,nX), ww, nu1(k,nX), nu2(k,nX)
          kiSS(k,nX)= j  ! SpS of EL "k"
          Count= Count +1  ! counter of read strings
!             write(*,'(a9, f4.0, f11.3, 5i5)') QSname(k,nX), g0(k,nX),      !@#$%*****************
!        +                   E(k,nX), KiSS(k,nX), nu1(k,nX), nu2(k,nX),
!        +                   nuGS(j,nX), nuGS(j+1,nX)-1
        enddo  ! k

        if(j.LT.HSS(nX)) goto 2
        if(Count.ne.Nnu(nX)-1) then
           write (*,'(/a9,i2,a21)') 'at nX=',nX, 'Count =/= Nnu(nX)-1'
      	 STOP 'My STOP'
        endif

        read(nFi,*) j  ! SpS of NUCLEUS
        k= Nnu(nX)
        read(nFi,'(a9, f4.0, 2f11.3, 2i5)') QSname(k,nX), g0(k,nX), &
     &                                E(k,nX), ww, nu1(k,nX), nu2(k,nX)
        kiSS(k,nX)= j  ! SpS of nucl
        Count = Nnu(nX)
!                write(*,'(a9, f4.0, f11.3, 5i5)') QSname(k,nX), g0(k,nX),      !@#$%*****************
!       +           E(k,nX), KiSS(k,nX), nu1(k,nX), nu2(k,nX), nuGS(j,nX)

!Continue reading "QSs...inp". Read AI ELs and prescribe SpS "kiSS(EL,nX)" ******************
  3     read(nFi,*) j  ! SpS
!               write(*,'(a40, i3, 3i5)')  'nX, SpS, kAI1(j,nX), kAI2(j,nX) =',    !@#$%**************************************
!              +                              nX, j,   kAI1(j,nX), kAI2(j,nX)
        do k = kAI1(j,nX), kAI2(j,nX)
           read(nFi,'(a9, f4.0, 2f11.3, 2i5)') QSname(k,nX), &
     &                      g0(k,nX), E(k,nX), ww, nu1(k,nX), nu2(k,nX)
           kiSS(k,nX)= j
           Count= Count +1  ! counter of lines read
!               write(*,'(a9, f4.0, f11.3, 3i5)') QSname(k,nX), g0(k,nX),          !@#$%******************
!              +                    E(k,nX), KiSS(k,nX), nu1(k,nX), nu2(k,nX)
        enddo  ! k
        if(j.LT.HSS(nX)-1) goto 3  ! < He-like, (H-like cannot have AI ELs)

        if(Count.ne.NST(nX)) then
           write (*,'(/a9,i2,a19)') 'at nX=', nX, 'Count =/= NST(nX)'
           STOP 'My STOP'
        endif
        close(nFi)  ! "QSs....inp" for current nX
!            write(*,'(/a40,i2//)') 'Finished reading "QSs...inp" for nX=',nX  !@#$%**************************************

        do k = 1, LastAI(nX)  ! all energy levels (ELs) of this XE
           if(k.eq.Nnu(nX)) cycle  ! skip nucl
           po1 = QSname(k,nX)(7:7)  ! (7:7) means "positions from 7 until 7" which contains p.q.n. of outermost electron
           pqn(k,nX)= char2int(po1)  ! p.q.n. of outer electron

           po1 = QSname(k,nX)(8:8)  ! orbital q.n.(s,p,d,f...) of outermost electron
           orb(k,nX)= char2int(po1)  ! orbital q.n. = 0,1,2,3, ...

           po1 = QSname(k,nX)(9:9)  ! number of equivalent electrons in outermost nl-subshell
           eqEL(k,nX)= char2int(po1)
!                write(*,'(i2,i5, a9, 3i4)') nX, k, QSname(k,nX), pqn(k,nX),
!    +                                            orb(k,nX), eqEL(k,nX)    !@#$%*********************
        enddo  ! k

!Check Yes/No equal E(k,nX) in DaBa. If YES, increase 2nd energy by 0.001 eV to avoid DE=0 in computations
        do k = 1, LastAI(nX)-1
        do k1= k+1, LastAI(nX)
           if(KiSS(k,nX) .ne. KiSS(k1,nX)) cycle
           if(E(k,nX) .eq. E(k1,nX)) then
              write(*,'(/a16, f10.3, a16, i2,2i6)') &
     &           'Equal energies=', E(k1,nX), 'for nX, k, k1=', nX, k, k1
              E(k1,nX)= E(k1,nX)+ 0.001
              write(*,'(a30)') 'Increased E(k1) by 0.001 eV'
           endif
        enddo  ! k1
        enddo  ! k
      enddo  ! nX

!****************  Read excitation cross-secs and f's from 4 files 'Exc....inp'. *******************

      MthdEX = 0  ! preliminary  values remain for no-excitation couples (kL,kU) of all,nX
      Ax = 0.  ! all nX, all kL,kU	coefs for excitation fitting formula
      Bx = 0.
      Cx = 0.
      Dx = 0.
      Ex = 0.
      flu = 0.  ! Absorption Oscillator Strength
      A = 0.  ! Einstein coef

      read(12,*) StrExc  ! Array of 4 elements in "Params0". Number of strings in each file "Exc..inp"
      do nX= 1, nXE
        nFi= 12+ 100*nX  ! Numbers of "Exc...inp" files are 112, 212, 312, 412
        read(nFi,'(a9)') title
        read(nFi,'(a9)') empty
        CountExc = 2  ! number of passed (read) strings

  6     read(nFi,*) j, LL, LU, mth, Axw, Bxw, Cxw, Dxw, Exw, Fxw, fw  ! "j" is SpS
        CountExc = CountExc + 1
!              if(CountExc.eq. 9) PAUSE

        if(LL.lt.Nnu(nX)) kL= nuGS(j,nX) -1+LL  ! Convert in-SpS number "LL" into full-list number "kL". Here "LL" is non-AI
        if(LL.gt.Nnu(nX)) kL= kAI1(j,nX) -1+(LL-200)  ! "LL" is AI EL
        if(LU.lt.Nnu(nX)) kU= nuGS(j,nX) -1+LU  ! "LU" is non-AI
        if(LU.gt.Nnu(nX)) kU= kAI1(j,nX) -1+(LU-200)  ! "LU" is AI

        DE= E(kU,nX) - E(kL,nX)
        if(DE .le. zero) STOP 'Excitation down in reading Exc...inp'

!               write(*,'(a40, 7i5, f11.3, i4)')
!     +                 	  'nX, j, #GS, LL, kL, LU, kU, DE, mth =',
!     +                      nX, j, nuGS(j,nX), LL, kL, LU, kU, DE, mth

        if(mth.eq.0) goto 6  ! skip this transition.'

        MthdEX(kL,kU,nX) = mth
            Ax(kL,kU,nX) = Axw
            Bx(kL,kU,nX) = Bxw
            Cx(kL,kU,nX) = Cxw
            Dx(kL,kU,nX) = Dxw
            Ex(kL,kU,nX) = Exw
           flu(kL,kU,nX) = -fw  ! correct (positive) value of Absorption Oscillator Strength
             A(kU,kL,nX) = 4.3392d7 *flu(kL,kU,nX) *(DE**2) &
     & 	                          * g0(kL,nX)/g0(kU,nX )

        if(CountExc .eq. StrExc(nX)) goto 7  ! The last line of "Exc....inp"
!	  then															   !@#$%**************
!           write(*,'(/a30, i2, 2i8)') 'nX, CountExc, StrExc(nX) =', 	   !@#$%**************
!     +                                 nX, CountExc, StrExc(nX)
!           PAUSE 												       !@#$%**************
!           goto 7   ! The last line of "Exc....inp"
!        endif                                                           !@#$%**************

        if(mth.eq. 5 .or. mth.eq.11) goto 6  ! Present DaBa does not use other methods

        write(*,'(/a12, i2, a59, 5i5)') 'In nX =', nX, &
     &     'Unknown method of fitting Excit CrosSecs: j, LL, LU, mth =', &
     &                                                j, LL, LU, mth
        goto 6
  7     close(nFi)
      enddo  ! nX

!****************************** Read 'Params1.inp'. *************************
      do nX= 1, nXE
        read(13,*) iniQS  ! level number for loading initial POPs of "nX"  in zone number La
        do La= 1, LaMx
          do k= 1, NST(nX)
            if(k.ne.iniQS) POPf(k,nX,La)= 1.d-10
            if(k.eq.iniQS) POPf(k,nX,La)= one - (NST(nX)-1)*1.d-10
          enddo
        enddo
      enddo

      do nX= 1, nXE
        read(13,*) AtMass(nX)  ! ion mass [a.u.] for Stark calculation of line widths.
      enddo  ! Note: Gauss FWHM of Kr lines is via TD/Mi(Kr)
      read(13,*) empty

      read(13,*) fluMin  ! minimal absorption oscillator strength. Spectral lines with flu < "fluMin" are
      read(13,*) comme  ! too weak vs continuum and/or instrumental noise, thus we exclude these lines from computations.

      read(13,*) AulMin  ! minimal Einstein A coef. Spectral lines with A < Aul are excluded due to same reason
      read(13,*) hvMin  ! [eV]; soft edge of hv(i) array
      read(13,*) hvMax  ! [eV]; hard edge of hv(i) array
      read(13,*) domNu  ! number of domains in array of photon energy points, hvV(iv)
      do i = 1,  domNu
        read(13,*) hehv(i), dvKv(i)  ! hard edges of domain, relative interval (dv/v) between hv points in the domain
      enddo
      read(13,*) empty

      read(13,*) Nh  ! number of plane layers _|_ z-axis
      read(13,*) Nr1  ! number of coaxial tubes within Core (La=1)
      read(13,*) Nr2  ! number of coaxial tubes within Halo (La=2)

      Nr= Nr1+Nr2  ! must be <= "LOSnMx" (now =200) that is reserved Max number of towards-detector LoSs

      read(13,*) comme
      read(13,*) empty

      read(13,*) hvPrint1,     hvPrint2  ! [eV] edges of PrintOut interval of  "Frames.dat". Print (181.
      read(13,*) hvPrint3(1),  hvPrint4(1)  ! [eV] edges of PrintOut interval of "SpInDi1.dat". Print (182
      read(13,*) hvPrint3(2),  hvPrint4(2)  ! [eV] edges of PrintOut interval of "SpInDi2.dat". Print (183
      read(13,*) hvPrint3(3),  hvPrint4(3)  ! [eV] edges of PrintOut interval of "SpInDi3.dat". Print (184
      read(13,*) empty

      read(13,*) aPIR  ! in-DaBa number of element for which PIR/PI shown in files "PIR....dat", (540+La
!ccc                      write(*,'(/a20, i2)') 'aPIR= ', aPIR
      read(13,*) nGaLor  ! the number of frame to be convolved with Gaussian and Lorentzian instrumental functions
      read(13,*) comme
      read(13,*) minGaLor, maxGaLor  ! [eV] Edges of interval in which instrumental function is known..
      read(13,*) comme  ! see comments in "Params1.inp"
      read(13,*) Ains, Bins, Cins  ! constants of quadratic fit to FWHM/hv of instrumental Gaussian (or
!                                      Lorentzian), namely, FWHM/hv = Ains + Bins*(hv[keV]) + Cins*(hv[keV])^2
      close(13)

      do La= 1, LaMx
         write(540+La,'(/a64, i2/)')  'PIR/PI for Be-like to H-like ions&
     & of element number', aPIR
         write(540+La,'(a33, i1, a41)')'tiSec    TeKeV    Dene     ni(', &
     &               aPIR, ')    Be-like   Li-like   He-like   H-like'
      enddo

!***************  Read coefs of fit formula for e-impact and photo ionization cross-sections from "Inz...inp".
!                Assign "1" to "bra(i,f,XE)" if Yes ioniz channel in "Inz...inp".  ******************************

      Aix = 0.  ! Aix-Dix are 4 coefs of e-impact ioniz cross-section (formula #4), see "InzXE....inp"
      Bix = 0.
      Cix = 0.
      Dix = 0.
      Eix = 0.  ! Eix-Hix are 4 coefs of photo-ioniz cross-section, see "InzXE....inp"
      Fix = 0.
      Gix = 0.
      Hix = 0.
      Eth = 0.  ! State-to-state non-reduced Ionization Threshold. In computations it is reduced by DPI(iSS1,nX)]
      bra = 0.  ! sign of Yes/No ionization channel (e-impact and photo) from "ki" to "kf".

      read(12,*) StrInz  ! From "Params0" read the number of strings in file "Inz.inp" (including the title)
      do nX= 1, nXE
        nFi= 13+ 100*nX  ! "Inz....inp" file #
        read(nFi,'(a9)') title
        CountInz = 1
  9     read(nFi,*) iSS1, iQS1, iSS2, iQS2, Axw, Bxw, Cxw, Dxw, &
     &                                 MePh, Exw, Fxw, Gxw, Hxw, thre  ! ioniz threshold
        CountInz = CountInz + 1

        if(iQS1.lt.Nnu(nX)) ki= nuGS(iSS1,nX) -1 +iQS1  ! "iQS1" is number of non-AI EL in short list.
!                                                         "ki"   is number of this EL in full list.
        if(iQS2.lt.Nnu(nX)) kf= nuGS(iSS2,nX) -1 +iQS2
        if(iQS1.gt.Nnu(nX)) ki= kAI1(iSS1,nX) -1 +(iQS1-200)  ! "iQS1" is number of AI EL in short list
        if(iQS2.gt.Nnu(nX)) kf= kAI1(iSS2,nX) -1 +(iQS2-200)  ! "iQS2" is number of AI EL in short list

!        write(*,'(a48, 7i5, f11.3)')                                     !@#$%**********************
!     +      'iSS1, #GS1, iQS1, ki, iSS2, #GS2, iQS2, thre =',            !@#$%**********************
!     +   iSS1, nuGS(iSS1,nX), iQS1, ki, iSS2, nuGS(iSS2,nX), iQS2, thre  !@#$%**********************

        if(kiSS(kf,nX) .ne. kiSS(ki,nX)+1) then
           write(*,'(/a20, 3i5)') 'XE, ki, kf =', nX, ki, kf
           STOP 'In "InzXE.inp" ion charge diff =/= 1'
        endif

        if(mePh.ne.4) then
           write(*,'(/a30, 4i6)') 'XE, ki, kf, mePh =', nX, ki, kf, mePh  ! print error info
           STOP 'In "Inz.inp" mePh =/= 4'
        endif

        Aix(ki,kf,nX)= Axw  ! Aix-Dix are 4 coefs of e-impact ioniz cross-section (formula #4), see "InzXE....inp"
        Bix(ki,kf,nX)= Bxw
        Cix(ki,kf,nX)= Cxw
        Dix(ki,kf,nX)= Dxw
        Eix(ki,kf,nX)= Exw  ! Eix-Hix are 4 coefs of photo-ioniz cross-section, see "InzXE....inp"
        Fix(ki,kf,nX)= Fxw
        Gix(ki,kf,nX)= Gxw
        Hix(ki,kf,nX)= Hxw
        Eth(ki,kf,nX)= thre  ! State-to-state non-reduced Ionization Threshold; in computations it is reduced by DPI(iSS1,nX)]
        bra(ki,kf,nX)= one  ! "one" means yes ionization channel (e-impact and photo) from "ki" to "kf".
!	                                         Otherewise bra remains =0, see above
        if(CountInz .LT. StrInz(nX)) goto 9
        close(nFi)
      enddo  ! nX

!*********************************  Read AI Probabilities from 'AIw...inp' *********************************.
      nChI= nint(sum(bra))          ! list of ionization channels, used by EmiAbso and Ws
      allocate(chX(nChI), chK(nChI), chKf(nChI))
      nChI= 0
      do nX= 1, nXE
      do k = 1, NST(nX)
      do kf= 1, NST(nX)
        if(bra(k,kf,nX).LT. 0.5) cycle
        if(KiSS(kf,nX).ne.KiSS(k,nX)+1) CALL Pause1('Ioniz channel between wrong SpSs')
        nChI= nChI+1
        chX(nChI)= nX;  chK(nChI)= k;  chKf(nChI)= kf
      enddo
      enddo
      enddo

      read(12,*) StrAIw  ! From "Params0.inp" read number of strings in "AIw...inp" (including title)
      close(12)  ! close  "Params0.inp"

      do nX= 1, nXE
        nFi= 14+ 100*nX  ! "AIw....inp"  files are ## == 114, 214, 314, 414
        read(nFi,'(a9)') title
        CountAIw = 1
  8     read(nFi,*) iSS1, iQS1,  iSS2, iQS2, AIw, trEn  ! must be AI EL to non-AI EL of next SpS;
!                         iQS1 & iQS2 are numbers in short lists of iSS1 & iSS2
        CountAIw = CountAIw + 1
!                  write(*,'(4i5, e14.6, i6)') iSS1,iQS1, iSS2,iQS2, AIw, CountAIw

        if(iQS1.le.Nnu(nX)) then  ! initial EL is non-AI
           write(*,'(/a30, 4i5)') 'nX, SSi, QSi =', nX, iSS1, iQS1
           STOP 'non-AI initial EL in "AIw  .inp"'
        else
           ki= kAI1(iSS1,nX)-1 +(iQS1-200)  !  "iQS1" is AI. "ki" is its # in full list of ELs.:
        endif

        if(iQS2.ge.Nnu(nX)) then  ! final EL is AI
          write(*,'(/a30, 4i5)') 'nX, SpSf, ELf =', nX, iSS2, iQS2
          STOP 'In "AIw...inp" final (after-AI) EL is AI'
        else
          kf= nuGS(iSS2,nX)-1 + iQS2  ! Final EL is non-AI; "kf" is its # in full list of ELs
        endif

!Consistancy control
        if( kiSS(kf,nX) .ne. kiSS(ki,nX)+1 ) then
          write(*,'(/4i5, f12.3)')  nX, ki, iSS1, iQS1, E(ki,nX)
          write(*,'( i10, 2i5, f12.3)') kf, iSS2, iQS2, E(kf,nX)
          STOP 'In "AIwXE.inp" SS(kf) =/= SS(ki)+1'
        endif

         EAI(ki,kf,nX)= trEn
        WAiz(ki,kf,nX)= AIw

        if(CountAIw .LT. StrAIw(nX)) goto 8
        close(nFi)
      enddo  ! nX


!***************************************************** Read "Params2.inp" *****************************
      read(14,*) FrL  ! [s] duration of each frame
      read(14,*) tstep  ! [s] time step of the computation.
      if(tstep .GT. FrL/10.) tstep = FrL/10.
         tstep = tstep *(1.-1.e-7)  ! This "-1.e-7" provides self-consistent exit of POPs and Jv(zone) from initial state,
      read(14,'(a9)') comme

      read(14,*) strt  ! [s] start time of the run must be >= 20 "tstep" before central time of 1st frame..
!                              see "STOP" 8 lines below
      read(14,*) StopTime  ! End-of-computation time. It must be > [central time of last orded frame +FrL/2 + tstep]
      read(14,*) tiInf  ! time to print "...LineInfo.dat", "...EmiAbso.dat", "EffSpIns.dat"
      read(14,'(a9)') empty  ! separation dots

      read(14,*) FrP  ! time [s] of centers of 8 frames of specific POWER from plasma  [W/eV/sr]
      if(FrP(1) .LT. strt+ 20.*tstep) &
     &                STOP 'Take "strt" in 20 (or more) tstep fromFrP(1)'

      read(14,*) tPo  ! ten t-points of scenario
      read(14,'(a9)') comme
      read(14,'(a9)') empty  ! separation dots

      read(14,*) HHt  ! height [cm] of plasma cylinder in "ntp" t-points
      read(14,*) R1t  ! radius [cm] of Core in "ntp" t-points
      read(14,*) R2t  ! radius [cm] of Halo in "ntp" t-points
      read(14,'(a9)') empty  ! separation dots

      read(14,*) rdi  ! distances [cm] between r=0 and "diagnostic" LOSs
!     write(*,'(/a20, 3f8.3)') 'rdi =', rdi

      do j = 1,13
         read(14,'(a9)') comme
      enddo

      do La = 1, LaMx
         read(14,*) W1D  !  1D w-array for reading strings of Params2.inp
         do i = 1, ntp
            ni1t(i,La) = W1D(i)  ! ion number density of XE=1 [i/cc] at t(i) in La
         enddo

         do nX = 2, nXE  ! elements 2,3,4
            read(14,*) W1D
            do i = 1, ntp
               to1t(i,La,nX) = W1D(i)  ! ni(nX)/ni(1) at t(i) in La
            enddo
         enddo
         read(14,'(a9)') empty
      enddo

      do j = 1, LaMx
         read(14,*) W1D
         do i = 1, ntp
            Tet(i,j) = W1D(i)  !  t-points of Te [eV] in zone #j
         enddo
      enddo
      read(14,'(a9)') empty

      do j = 1, LaMx
         read(14,*) W1D
         do i = 1, ntp
           TDt(i,j) = W1D(i)  !  t-points of TD [eV] in zone #j
         enddo
      enddo
      read(14,'(a9)') empty

      do j = 1, LaMx
         read(14,*) W1D
         do i = 1, ntp
           bpt(i,j) = W1D(i)  !  t-points of e-beam part of EED in zone #j
         enddo
      enddo
      read(14,'(a9)') empty

      do j = 1, LaMx
         read(14,*) W1D
         do i = 1, ntp
           bct(i,j) = 1000.*W1D(i)  !  t-points of central energy [eV] of e-beam in EED, zone #j; [keV] to [eV]
         enddo
      enddo
      read(14,'(a9)') empty

      do j = 1, LaMx
         read(14,*) W1D
         do i = 1, ntp
           bwt(i,j) = 1000.*W1D(i)  !  t-points of width [eV] of e-beam in EED for zone #j;  [keV] to [eV]
         enddo
      enddo
      read(14,'(a9)') empty

      read(14,*) nXinf  ! For what element (nX#) you want info regarding contacts of ELs
      read(14,*) nqInf  ! For how many ELs (<101) of this XE?
      read(14,*) LaInf  ! For what zone# ?
      do k= 1, nqInf
         read(14,*) AskInf(k)  ! DaBa number of EL chosen for printing PM-info in file (49
      enddo
      close(14)

!************************  Find "LastFr" that is number of frame last-before-StopTime	 **********
      do k = 1, mSpe
         if((FrP(k)+FrL/2.) .LT. StopTime) LastFr= k
      enddo
      write(*,'(/a11, i2)') 'LastFr =', LastFr

      SpInEf = zero  ! SpInEf(La,hv) is 4pi-average RF [W/cm^2/sr/eV] for Win, Wab, WphI and WiRR. ==0 is used in 1st-step
      SpeY   = zero  ! t-depe spectral yield [J/keV/sr] gathered since t0 until current "tf"

      Return
      END SUBROUTINE ! of INTRO subr


      integer function char2int(symbol)
      use co4_util
      implicit none
      character*1 symbol
        SELECT CASE (symbol)
         CASE (' ')
           char2int = 1
         CASE ('0':'9')
           char2int = ichar(symbol) - 48
         CASE ('s')
           char2int = 0
         CASE ('p')
           char2int = 1
         CASE ('d')
           char2int = 2
         CASE ('f')
           char2int = 3
         CASE ('g')
           char2int = 4
         CASE ('h')
           char2int = 5
         CASE ('n')
           char2int = 0
         CASE ('l')  ! in 4l AI ELs of [He], say neon
           char2int = 0
         CASE DEFAULT
           WRITE (*,*) symbol, ' not convertible into integer'
           CALL Pause1('STOPped in function char2int')
        END SELECT
      END FUNCTION 


      SUBROUTINE LineList()  ! List spectral lines along hv;  file #30.
      use mo1co4, nX_state=>nX
      use co4_util
      implicit none
      integer nX, lin, k, k2, lw, iw
      integer lnew, lmin, nXmin
      real(8) hvCmin,	Alamda
      open (30, file= 'LineList.dat')
      write(30,'( /a27, e7.1, a7, f6.4, a15, f4.3, a2, f5.1, a5)') &
     &     'Spectral lines with Aul >', AulMin,   ', flu >', fluMin, &
     &          'in interval (',  hvMin/1.d3, '-', hvMax/1.d3, ') keV'
      write(30,'(/a79/)') 'XE  SpS   hvC(eV)   Lambda(A)     A(Hz)    Up&
     &per Level      Lower Level     flu'

      linM4= 0  ! total number of chosen lines of ALL XE
      do nX= 1, nXE
        lin= 0  ! counter of Spectral Lines in this nX
        do k  = 1,   NST(nX)-1  ! Lower state
        do k2 = k+1, NST(nX)  ! Upper state

          if(kiSS(k,nX).ne.KiSS(k2,nX)) goto 1  ! Line impossible

          lin= lin+1
!ccc                                  write(*,'(a26,5i5)') 'nX, NST(nX), k, k2, lin=',   !@#$%************
!ccc     +                                   nX, NST(nX), k, k2, lin
          nLoh(lin,nX)= k  ! Lower level# prior to distributing line numbers along their hvC
          nUph(lin,nX)= k2  ! Upper
          hvCh(lin,nX)= E(k2,nX)-E(k,nX)  ! Center of spectral line [eV]

!         Supress weak lines
!ccc                              write(*,'(a30,i3,2e10.3,f10.3)') 'nX, flu, A, hvCh(lin,nX) =', !@#$%*************
!ccc     +                        nX, flu(k,k2,nX), A(k2,k,nX), hvCh(lin,nX)

          if((flu(k, k2,nX) .LT. fluMin)    .or. &
     &          (A(k2,k ,nX) .LT. AulMin)    .or. &
     &         (hvCh(lin,nX) .LT. 1.1*hvMin) .or. &  ! line softer than hvMin, "*1.1"	for avoiding half-lines
     &         (hvCh(lin,nX) .GT. 0.9*hvMax)) then  ! line harder then hvMax;
               A(k2,k,nX) = zero  ! kill this line for shorter computation time ..
                      lin = lin-1  ! exclude this (k,k2) line from the numbering
          endif
!ccc                        write(*,'(a20, i5)') 'lin=', lin          !@#$%**************
!ccc                        PAUSE                                     !@#$%**************
  1       continue
        enddo  ! k2
        enddo  ! k
        linM(nX)= lin  ! number of this-XE lines in the domain
        linM4= linM4 +linM(nX)  ! same for all XEs
!ccc               write(*,'(/a31,i2,3i6)') 'nX, NST(nX), linM(nX), linM4=',   !@#$%************
!ccc     +                                   nX, NST(nX), linM(nX), linM4      !@#$%************
      enddo  ! nX

      if(linM4.ge.MNL) then
        write(*,'(a20,i6, a4,i6)') 'Increase MNL=', MNL, 'to', linM4
        CALL Pause1('see the message above')
      endif

!*************  Arrange lines of all XE in one LineList according to their "hvC".  *****************
      do lnew = 1, linM4  ! It will be a Line# after regulation over hvC
        hvCmin= 1.d7  ! arbitrary value before search
        do nX = 1, nXE
          do lw= 1, linM(nX)  ! check all lines found in the range
            if(hvCh(lw,nX) .LT. hvCmin) then  ! for finding minimal hvC among all lines of all XEs
              hvCmin= hvCh(lw,nX)  ! smaller hvC found
              lmin= lw  ! remember line# of this smaller hvC
              nXmin= nX  ! remember XE#   of this smaller hvC
            endif
          enddo
        enddo  ! search completed
        hvC(lnew)= hvCh(lmin,nXmin)
        nLo(lnew)= nLoh(lmin,nXmin)
        nUp(lnew)= nUph(lmin,nXmin)
        nX3(lnew)= nXmin  ! XE# of this line
        hvCh(lmin,nXmin)= 7.d7  ! excludes a possibility to pick up this line again
      enddo

!  Print common (all-XE) line list into file #30
      do iw = 1, linM4
        Alamda= eVA/hvC(iw)  ! A
        write(30,'(i2, i4, f11.3, f12.4, e11.3, i6, a1, a9, i7,&
     &              a1, a9, f6.3)') nX3(iw), kiSS(nUp(iw),nX3(iw)), &
     &        hvC(iw), Alamda, A(nUp(iw),nLo(iw),nX3(iw)), nUp(iw),'=', &
     &        QSname(nUp(iw),nX3(iw)),nLo(iw), '=', &
     &        QSname(nLo(iw),nX3(iw)), flu(nLo(iw),nUp(iw),nX3(iw))
      enddo
      close(30)

      write(*,'(i7, a15)') linM4, 'spectral lines'
      write(*,'(a24,f10.3,a4)') 'first line is at hv =', hvC(1),    'eV'
      write(*,'(a24,f10.3,a4)') ' last line is at hv =', hvC(linM4),'eV'
      Return
      END SUBROUTINE ! of "LineList" subr


      SUBROUTINE hvPoints()  ! Build the array of hv points
      use mo1co4
      use co4_util
      implicit none
      integer iv, j
      real(8) dvTOv
      integer ic, icL

      hvV(1)= hvMin
      dvTOv = dvKv(1)
      nSeg = 1
      segBeg(1)= 1
      segD(1)= dvTOv
      do iv = 2, nvL
         hvV(iv)= hvV(iv-1)*(1.+dvTOv)
         if(iv .eq. nvL .and. hvV(iv) .LT. hvMax) then
            write(*,'(/a14, i6, a15, f10.3, a9, f10.3)') &
     &            'Came to nvL=', nvL, 'but hvV(hvL) =', hvV(nvL), &
     &            ' < hvMax=', hvMax
            STOP 'hvV(nvL) < hvMax; incr nvL'
         endif
         do j = 1, domNu  ! serial number of hv domain
            if(hvV(iv-1) .LT. hehv(j).and. &
     &          hvV(iv)   .GE.	hehv(j) ) then
               hvV(iv) = hehv(j)
               dvTOv = dvKv(j+1)
               nSeg = nSeg+1
               segBeg(nSeg)= iv
               segD(nSeg)= dvTOv
            endif
         enddo
         if(hvV(iv) .GT. hvMax) then
             nvM = iv
             goto 2
         endif
      enddo

  2   segBeg(nSeg+1)= nvM+1
      Write(*,'(/i20, a27)') nvM, 'points in full hv interval'
      write(*,'(a23, f6.2, a12, f9.1)') 'hvV(1)=',   hvV(1), &
     &                                   'hvV(nvM)=', hvV(nvM)
!      do iv = 1, nvM
!         write(341,'(i9, f12.3)') iv, hvV(iv)
!      enddo

!Control of consistency:
      do iv = 2, nvM
         if(hvV(iv) .le. hvV(iv-1)) then
           write(*,'(a9,i7, a11, f14.7, a15, f14.7)') 'For iv =', iv, &
     &                'hvV(iv)=', hvV(iv),  '<= hvV(iv-1)=', hvV(iv-1)
           CALL Pause1('Error #1 in hv sequence')
         endif
      enddo

!***   Re-calculate spectral response of each detector from hv array of input files to hv array of present computation

      do j = 1, mDet  ! each detector
        do iv= 2, nvM  ! serial numbers of all hv points of the code
           do ic = 1, npInpRes(j)-1  ! serial numbers of hv points of input file

              if(hvRes(ic,j).lt.hvV(iv) .and. hvV(iv).le.hvRes(ic+1,j)) &
     &             icL= ic
           enddo
           Frac= (hvV(iv)-hvRes(icL,j)) / (hvRes(icL+1,j)-hvRes(icL,j))
           Resp(iv,j)= InRes(icL,j)+ Frac*(InRes(icL+1,j)-InRes(icL,j))  ! Response on hv array of the code
        enddo
      enddo
      Return
      END SUBROUTINE ! of "hvPoints" subr


      SUBROUTINE PowYie()  ! is CALLed (from MAIN) on each t and computes Specific Power of plasma radiation
      use mo1co4  ! & Radiation Yield in each frame, file (181.
      use co4_util
      implicit none  ! IMPO: this subr is CALLed from outside La-loop, thus here La = LaMx+1 but La isn't used.
      integer iv, j, i, k
      real(8) dhv

      real(8), save ::  FrRe(nvL), FrGaConv(nvL), FrLorConv(nvL), rj(LOSnMx), &
     &          SpPowCh(nvL, LOSnMx), SpIn1, SpIn2, SpIn3, ex1, ex2  ! [W/eV/sr] specific power along j-th towards-detector chord, same for all heights

      dh  = HH/Nh
      dr1 = R1/Nr1  ! Note: Nr1+Nr2 must be < "LOSnMx" in mo1.for (now=100)
      dr2 = (R2-R1)/Nr2
      Vco	= HH*pin* R1**2  ! [cm3] volume of Core
      Vha	= HH*pin*(R2**2 - R1**2)  ! [cm3] volume of Halo

      SpPowCh = zero  ! [W/eV/sr] specific power along j-th towards-detector chord, same for all heights
      do iv= 1, nvM
        ab1 = abTot(1,iv)  ! absorption coef (corrected for induced emission) [1/cm] in Core
        So1 = zero
        if(abs(ab1) .gt. 1.d-20) So1 = emTot(1,iv)/ab1  ! [W/eV/sr/cm2]. Excluded /0; notice that "ab1" can be negative (POPs inversion)
!                                                         but "SpIn" remains > 0 because ab1 < 0 makes [1-dexp] < 0
        ab2 = abTot(2,iv)  ! Halo around Core
        So2 = zero
        if(abs(ab2) .gt. 1.d-20) So2 = emTot(2,iv)/ab2  ! [W/eV/sr/cm2]. Excluded /0; see 5 lines above

!       write(*,'(/a40, e7)') 'Came to j-loop in Core, iv =', iv

!		Detector sees cylindrical plasma as plane radiating rectangle.
!         Within RHS (vs image of z axis) of this rectangle, we take 1 side-on LOS thru each small rectangle dh*dr1.

        do j = 1, Nr1  ! Coaxial tubes around z axis within Core. According to the comment above,
!                              "j" is also the number of side-on LoS at any h.
          rj(j)= dr1*(j-0.5)  ! [cm] central r of j-th thru-Core tube; rj(j) < R1
          pa1 = 2.*sqrt(R1**2 - rj(j)**2)  ! chord path through core; same for all heights along z
          pa2 = sqrt(R2**2 - rj(j)**2)- pa1/2.  ! one-side path of this chord thru j-th tube, equal for all heights
          ex1 = exp(-ab1*pa1)
          ex2 = exp(-ab2*pa2)

!             write(*,'(a30, i3, 7e9.2)') 'j, rj, pa1, pa2, ab1, ab2 =',
!     +                                    j, rj(j), pa1, pa2, ab1, ab2

      	SpIn(iv,j)= So2*(1-ex2)*ex1*ex2 + &  ! [W/eV/sr/cm2] specific intensity of radiation along
     &                 So1*(1-ex1)*ex2 + So2*(1-ex2)  ! j-th side-on LoS at any heights

          SpPowCh(iv,j) = SpIn(iv,j)*dh*dr1  ! [W/eV/sr] specific POWER radiated along j-th side-on LoS at any h.

!          if(iv.eq.9000) write(*,'(a33, i3, f9.5, e9.2)')
!     +          'Core: j, rj, SpPowCh(iv,j)=', j, rj(j), SpPowCh(iv,j)

        enddo  ! j within Core

        do j = Nr1+1, Nr  ! Coaxial tubes outside Core, i.e. thru Halo only.
          rj(j)= R1+ dr2*(j-0.5-Nr1)  ! [cm] center of j-th tube.  R1 < rj(j) < R2
          pa2  = 2.*sqrt(R2**2 - rj(j)**2)  ! chord path through Halo; equal for all heights along z
          ex2  = exp(-ab2*pa2)

!             write(*,'(a30, i3, 7e9.2)') 'In Halo: j, rj, pa2, ab2, ex2 =',
!    +                                           j, rj(j), pa2, ab2, ex2

          SpIn(iv,j)= So2*(1-ex2)  ! [W/eV/sr/cm2] specific intensity of radiation along j-th side-on LoS at any h.
          SpPowCh(iv,j)= SpIn(iv,j)*dh*dr2  ! [W/eV/sr] specific POWER due to this LoS and its exit area = dh*dr2.

!                if(iv.eq.9000) write(*,'(a33, i3, f9.5, e9.2)')
!     +              'Halo: j, rj, SpPowCh(iv,j)=', j, rj(j), SpPowCh(iv,j)
        enddo  ! j within Halo

        SpPow = zero  ! [W/eV/sr] Spectral power radiated by entire plasma towards side-on detector
        do j = 1, Nr  ! All side-on LoSs thru RHS of 1 horizontal (_|_ z) strip dh within rectangle area.
           SpPow(iv)= SpPow(iv)+ 2.*Nh*SpPowCh(iv,j)  ! Here RHS of rectangular area. RHS+LHS give factor "2", Nh is number of strips dh.
        enddo

!        write(*,'(a50, e9.2, i7)') 'Came to Yield. SpPow(iv), iv=',
!     +                                             SpPow(iv), iv

!Collect Radiation Yield during each of "LastFr" frames [J/eV/sr] i.e. t-integrate "SpPow(iv) within a frame
        do i = 1, LastFr
          if((FrP(i)-FrL/2.).LE.ti .and. ti.LT.(FrP(i)+FrL/2.)) &  ! ti is inside Frame #i
     &         FrYie(iv,i)= FrYie(iv,i) + tstep*SpPow(iv)  ! [J/eV/sr] From-plasma Radiation Yield during frame #i
        enddo

        SpeY(iv)=  SpeY(iv) + tstep*SpPow(iv)  ! [J/eV/sr] = [kJ/keV/sr] energy radiated by the plasma since t0 till StopTime
      enddo  ! iv

!      do j = 1, Nr
!         write(*,'(a33, i3, f9.5, e12.4)')
!     +      'j, rj, SpPowCh(iv=9000,j)=', j, rj(j), SpPowCh(9000,j)
!      enddo
!      STOP 'My STOP'

      if(tf .GE. StopTime) then  ! Last visit to subr "PowYie"
        do iv = 1, nvM
           if(hvPrint1.LE.hvV(iv) .and. hvV(iv).LE.hvPrint2) &  ! hv-interval of "Frames.dat"
     &         write(181,'(f10.6, 29e11.4)') hvV(iv)/1.e3, &  ! [keV]
     &             FrYie(iv,1), FrYie(iv,2), FrYie(iv,3), FrYie(iv,4), &  ! [kJ/keV/sr] Energy radiated by plasma during one frame
     &             FrYie(iv,5), FrYie(iv,6), FrYie(iv,7), FrYie(iv,8), &
     &                               SpeY(iv), &  ! [kJ/keV/sr] Energy radiated by plasma since t0 till "StopTime"
     &                               Resp(iv,1), &  ! [arb.u.] Response of 1st detector on hv array of the code. The 1st detector is spectrometer (that for frames of spectral yield)                           !
     &             FrYie(iv,1)*Resp(iv,1), FrYie(iv,2)*Resp(iv,1), &  ! [arb.u.]
     &             FrYie(iv,3)*Resp(iv,1), FrYie(iv,4)*Resp(iv,1), &
     &             FrYie(iv,5)*Resp(iv,1), FrYie(iv,6)*Resp(iv,1), &  ! [arb.u.]
     &             FrYie(iv,7)*Resp(iv,1), FrYie(iv,8)*Resp(iv,1), &
     &                               SpeY(iv)*Resp(iv,1)  ! [arb.u.]
        enddo

!Convolve one frame (# nGaLor) with Gaussian and Lorentzian instrumental functions
         open(191, file= 'FrameGauLor.dat')
        write(191,'(a53, i2)') 'Spectrogram (III.3) [arb.u.] computed in&
     &  frame number', nGaLor
        write(191,'(a61)') 'convolved with Gaussian and Lorentzian instr&
     &umental functions'
        write(191,'(a41)') 'given in the last line of file "Params1".'
        write(191,'(/a47)') 'hvKeV     (III.3)    GauConv    LorConv'

        FrGaConv = zero
        FrLorConv= zero
        do iv = 1, nvM
           FrRe(iv)= FrYie(iv,nGaLor)*Resp(iv,1)  ! [arb.u.] 2D to 1D array
        enddo
        CALL GauInstrConvo(FrRe, FrGaConv)  ! Convolution with Gaussian instrumental function
        CALL LorInstrConvo(FrRe, FrLorConv)  ! Convolution with Lorentzian instrumental function

        do iv = 1, nvM
          if(hvV(iv).LE. MinGaLor) cycle
          if(hvV(iv).GE. MaxGaLor) cycle
          write(191,'(f15.6, 9e11.4)') hvV(iv)/1.e3, &  ! [keV]
     &                              FrRe(iv), FrGaConv(iv), FrLorConv(iv)  ! [arb.u.]
        enddo
      endif  ! tf >= stopTime

!********  Side-on hv-integrated images of cylindrical plasma  at ti = tiInf.
!********  I use radial points rj(j) & along-chords SpIn(iv,j) computed above.

      if((tiInf-tstep/2.) .LE. ti .and. ti.LT. (tiInf+tstep/2.)) then
         do i = 1, imgs  ! all imaging cameras
            do j = 1, Nr  ! all chords; their r= rj(j) becomes r-points in each image
               Image(i,j) = 0.
               do iv = 2, nvM
                 dhv = hvV(iv) - hvV(iv-1)
                 Image(i,j)= Image(i,j)+ SpIn(iv,j)*Resp(iv,4+i)*dhv
               enddo  ! iv
               write(184+i,'(f7.2, f9.4)') rj(j)*1.e4, &  ! [cm] to [mcm]
     &                                 Image(i,j)/Image(i,1)
            enddo  ! j-th LOS
            close(184+i)
         enddo  ! i-th camera
      endif

!********  Specific intensity of radiation on exit from plasma along 1,2,3-th side-on "diagnostic" LOSs is
!********  denoted "diSpIn(hv, diLOS#)".[W/eV/sr/cm2] & is calculated at ti = "tiInf" using known "SpIn(iv,j)"

      if((tiInf-tstep/2.) .LE. ti .and. ti .LT. (tiInf+tstep/2.)) then
        open(182, file= 'SpInDi1.dat')  ! Specific Intensity [kW/keV/sr/cm2] along 1st "diagnostic" LOSs on its exit from plasma.
        open(183, file= 'SpInDi2.dat')  ! Specific Intensity [kW/keV/sr/cm2] along 2nd ......  [side-on LOSs indepe of height]
        open(184, file= 'SpInDi3.dat')  ! Specific Intensity [kW/keV/sr/cm2] along 3rd ........
        do i = 1, diLOSn  ! all "diagnostic" LOSs (here diLOSn =3)
            write(181+i,'(a60)')  'hvKeV      SpIn     tauCore   tauHalo&
     &   Response  SpeArbU'
        enddo

        open(333, file= 'AlongCeLOS.dat')
           write(333,'(a60)')       'hvKeV   Interf1   Interf2   Interf3&
     &   k1x2R1   k2xR2mR1'

        do iv= 1, nvM
          ab1 = abTot(1,iv)  ! absorption coef (corrected for induced emission) [1/cm] in Core
          So1 = zero
          if(abs(ab1) .gt. 1.d-20) So1 = emTot(1,iv)/ab1  ! [W/eV/sr/cm2]. Excluded /0; notice that "ab1" can be negative (POPs inversion)
!                                                         but "SpIn" remains > 0 because ab1 < 0 makes [1-dexp] < 0
          ab2 = abTot(2,iv)  ! Halo around Core
          So2 = zero
          if(abs(ab2) .gt. 1.d-20) So2 = emTot(2,iv)/ab2  ! [W/eV/sr/cm2]. Excluded /0; see 5 lines above

          do i = 1, diLOSn  ! all "diagnostic" LOSs
             if(rdi(i) .GT. R2) STOP ' rdi(i) > R2 '
             if(rdi(i) .GE. R1)  then
                pa2= 2.*sqrt(R2**2 - rdi(i)**2)  ! [cm] thru-Halo-only path of i-th diagnostic LOS
                diSpIn(iv,i)= So2*(1-exp(-ab2*pa2))  ! [W/eV/sr/cm2] on exit of i-th (side-on) diagnostic LOS from plasma (at any height)
             else
                pa1= 2.*sqrt(R1**2 - rdi(i)**2)  ! [cm] thru-Core path of (side-on) i-th diagnostic LOS at any height
                pa2= sqrt(R2**2 - rdi(i)**2)- pa1/2.  ! one-side path of this LOS thru Halo, equal for all heights
                diSpIn(iv,i)= &  ! [W/eV/sr/cm2] specific intensity of radiation along this LOS
     &                       So2*(1-exp(-ab2*pa2))*exp(-ab1*pa1 -ab2*pa2) &
     &                     + So1*(1-exp(-ab1*pa1))*exp(-ab2*pa2) &
     &                     + So2*(1-exp(-ab2*pa2))
             endif
             if(hvPrint3(i).LE.hvV(iv) .and.hvV(iv).LE.hvPrint4(i)) &  ! in hv-interval of i-th diagnostic LOS .
     &           write(181+i,'(f10.6, 9e10.3)') hvV(iv)/1.e3, &  ! [keV]
     &              diSpIn(iv,i), &  ! [kW/keV/sr/cm2] Specific Intensity of radiation on exit from plasma along i-th "diagnostic" LOS
     & 		     ab1*pa1, ab2*pa2, &
     &              Resp(iv,1+i), &  ! [arb.u] Response of (1+i)-th spectrometer (that on i-th diagnostic LOS) .
     &              diSpIn(iv,i)*Resp(iv,1+i)  ! [arb.u].Diagnostic LOS #i is towards spectrometer #(i+1)    .                           !
          enddo  ! i

!********  Specific intensity of radiation [W/eV/sr/cm2] on three interfaces along central side-on LOS (that through z axis)
!********  at ti = tiInf. To be printed in file "AlongCeLOS.dat". No spectrometer, no spectral response

          pa1= 2.*R1  ! Through-Core path of central side-on LOS
          pa2= R2-R1  ! Path of central side-on LOS thru Halo before entry into Core
          ex1= exp(-ab1*pa1)
          ex2= exp(-ab2*pa2)
          SpIn1= So2*(1.-ex2)  ! [W/eV/sr/cm2] from Halo into Core along central side-on LOS
          SpIn2= &  ! [W/eV/sr/cm2] from Core into Halo along central side-on LOS
     &            SpIn1*ex1 &  ! Attenuation of SpIn1 in Core
     &          + So1*(1.-ex1)  ! added by the Core
          SpIn3= SpIn2*ex2 +SpIn1  ! [W/eV/sr/cm2] Specific intensity of radiation on exit from plasma along central side-on LOS

          write(333,'(f10.6,9e10.3)') hvV(iv)/1.e3, SpIn1, SpIn2, SpIn3, &  ! [keV], [kW/keV/sr/cm2]
     &                                 ab1*pa1,  ab2*pa2
        enddo  ! iv
        close(333)
      endif  ! if(t

!Compute this-ti signals of three Power Detectors (former PCDs) using each-ti "SpPow(iv)" and
!******** spectral response of these detectors "Resp(iv,k)",  Instruments # = 6+k =7,8,9.

      PowDet = 0.  ! [W/sr]
      PDsign = 0.  ! [arb.u.]
      do iv = 2, nvM
         dhv = hvV(iv)-hvV(iv-1)
         PowDet= PowDet + SpPow(iv)*dhv  ! [W/sr]
         do k = 1, nPD  ! all power detectors
            PDsign(k)= PDsign(k)+ SpPow(iv)*dhv*Resp(iv,6+k)  ! [arb.u]
            if(iv.eq.nvM) write(186+k,'(3e12.4)') ti, &  ! [s]
     &               	          PowDet*FoPi/1.e12, PDsign(k)  ! [TW], [arb.u.]
         enddo  ! k
      enddo  ! iv
      Return
      END SUBROUTINE ! of 'PowYie subr


      SUBROUTINE AtKins()  ! For known La,nX run Atomic Kinetics from "ti" to "tf" using
      use mo1co4
      use co4_util
      use co4_numerics, only: PropagatePOP  ! all params, W's, POPs  of t=ti. Note: these POPs are POPi(k,nX,La).
      implicit none  ! "Atkins" produces POPf(k,nX,La), that are POPs at t = tf.
      integer k, j, ifail
      real(8)  Sum1

      CALL Ws()  ! calculate all transition probabilities mentioned in the Rate Equations

      CALL PMg0  ! PM(k,kf), Wout(k), WoutXE(k,nX,La) for g0 case

      do k= 1, NST(nX)
        POP(k) = POPi(k,nX,La)  ! Load POPs in 1D array. 1D is request of d02
      enddo

!********************  Integrate the rate equations:

!ccccc                      write(*,'(a35, i2)') 'Came to D02EAF, La=', La     !@#$%********************
      CALL TimOn(20)
      CALL PropagatePOP(NST(nX), tf-ti, PM, POP, ifail)
      CALL TimOff(20)
!ccccc                      write(*,'(a35, i2)') 'Out from D02EAF, La=', La    !@#$%********************

      if(ifail.ne.0) CALL Pause1('ifail =/= 0 in d02. My STOP')

!Consistency Control of POPs obtained:
      SumP= zero
      do k= 1, NST(nX)
        if(BE(k,nX,La).lt.1.d-3 .AND. POP(k).gt.zero) then
          write(*,'(a36, i4, a29)') 'After d02 found POP on dead lev#', &
     &     k, ', which has BE, POP and POPi ='
          write(*,'(f9.4, 2e11.3)')  BE(k,nX,La), POP(k), POPi(k,nX,La)
          CALL Pause1('POP in dead EL')
        endif

        if(POP(k).lt.-1.d-9) then  ! Note: NAG d02 with "tolD02"= 1.d-7 at some t-step gave |sumPOP - 1| = 1.e-8
           Write(*,'(//a29, e10.2, a17, i2, i4, e14.6/)') &  ! Some very small POPs may be negative |POP|<1.e-12
     &        'found POP < -1.d-9;  POP=', POP(k), &  ! If these negative values are < -1.e-9 we send screen info
     &        'for XE, EL, BE=', nX, k, BE(k,nX,La)
           POP(k) = zero  ! change them to 0
        endif
        sumP= sumP+ POP(k)
      enddo

      if (abs(SumP-one) .gt. 1.d-5) then
          write( *,'(/a68, 1pe9.1)')  'My STOP after d02 because SumPOPs&
     & differs MUCH from 1, namely, by',  SumP-one
          CALL Pause1('see the message above')
      endif

!Correction of POPs to SUM==1
      Sum1= zero
      do k= 1, NST(nX)
         POP(k)= POP(k)/sumP
         sum1= sum1 + POP(k)
      enddo
!        write(*,'(a35,1pe10.2)') 'Corrected: SumPOPs-1 =', Sum1-one
      if(abs(Sum1-one).gt. 1.d-12) CALL Pause1('insufficientR correction')

!  save 1D arrays POP(k) and BE(k) [computed for "tf"] in 3D arrays for loading in POP and BE in
!                                 Scenario of next "ti" == present "tf" for proper "La" and "XE"
      do k= 1, NST(nX)
        POPf(k,nX,La)= POP(k)  ! save as 'tf" value for loading in POPs in Scenario for next ti
      enddo

      do j= FSS(nX), HSS(nX)+1
        POPZ(j,nX,La)= zero  ! relative abundance of ionization stage
      enddo
      do k= 1, NST(nX)
        POPZ(KiSS(k,nX),nX,La)= POPZ(KiSS(k,nX),nX,La) + POP(k)
      enddo

      do j= FSS(1), HSS(1)+1  ! all SS of nX = 1
         if(POPZ(j,1,La) .lt. 1.d-40) POPZ(j,1,La)= 1.d-40  ! FOR ORIGIN processing
      enddo

      if(nX.eq.1 .and. tf.LE.StopTime) &
     &         write(115+La,'(e9.4, f7.3, 20e10.4)') tf, &
     &                          Te(La)/1000., Dene(La), Den(nX,La), &
     &                        POPZ(HSS(1)-3,nX,La), &
     &                        POPZ(HSS(1)-2,nX,La), POPZ(HSS(1)-1,nX,La), &
     &                        POPZ(HSS(1)  ,nX,La), POPZ(HSS(1)+1,nX,La)
      Return
      END SUBROUTINE ! of 'AtKins' subr


      SUBROUTINE redPI()  ! For (La,nX) calculate from-the-ground-state
      use mo1co4  ! ionization energies of Z-stages (PIR) in the Ion-Sphere approach
      use co4_util
      implicit none
      integer j
      real(8) SpheR

      do j = FSS(nX), HSS(nX)  ! all ionizible SpSs of nX
        SpheR= ( 3.*(j-1)/FoPi/Dene(La) )**third  ! [cm], j-1 is the charge of ion, see Manual (AII.2)
        DPI(j,nX,La)= 2.*RyeV *j *a0/SpheR  ! [eV], Manual (AII.5).
        PIR(j,nX,La)= PI(j,nX) - DPI(j,nX,La)
        if(PIR(j,nX,La) .LT. PI(j,nX)/2.)	STOP '  PIR < Pi/2'
      enddo

      if(nX.eq.aPIR) write(540+La,'(e10.4, f7.3, 20e10.4)') ti, &
     &                           Te(La)/1000.,Dene(La), Den(nX,La), &
     &                           PIR(HSS(nX)-3,nX,La)/PI(HSS(nX)-3,nX), &
     &                           PIR(HSS(nX)-2,nX,La)/PI(HSS(nX)-2,nX), &
     &                           PIR(HSS(nX)-1,nX,La)/PI(HSS(nX)-1,nX), &
     &                           PIR(HSS(nX)  ,nX,La)/PI(HSS(nX)  ,nX)
      Return
      END SUBROUTINE ! of 'redPI' subr


      SUBROUTINE LevStW()  ! For given (La,nX) compute J-Stark FWHM of all ELs "LvJW(La,nX,k)" [eV]
      use mo1co4  ! following Refs [8,9].and limited by uncertainty principle.
      use co4_util
      implicit none  ! "k" is # of energy level
      integer iX, k, kw, k1

!  in this subr e = m = (h/2pi) = 1; For conversion to CGS units see http://en.wikipedia.org/wiki/Atomic_units
!  the energy   unit is 1 hartree = 27.211396 eV = 2*Ry = 4.359810e-18 J; "har" in code
!  the length   unit is 1 bohr    = 0.52917725e-8 cm; in the code == a0
!  the velocity unit is c/137.036 = 2.187691e+08 cm/s NIST CODATA; electron velo on the 1st Bohr orbit
!                    or c*Alfa  ,   where Alfa = 1/137.036 is the fine structure constant of Sommerfeld (1916)
!  the E-field  unit is   e/a0^2  = 5.14220652e9 V/cm

      TeAU = Te(La)/har  ! 1 hartree = 27.211396 eV
      TiAU = Tion(La)/har
      DeAU = Dene(La)*1.48185e-25  ! Dene [e/cc] * a0^3 [cm^3/AU of volume] = e/(AU of volume)
      do iX= 1, nXE  ! types of perturbing IONs, including "radiator" [which has nX of CALL "AtKins"]
        DiAU(iX)= Den(iX,La)*1.48185e-25
         WSr(iX)= (CoSp/DiAU(iX))**third  ! Bohr, JS (3.1) dist betw ions of same XE (Wigner-Seitz radius)
         Deb(iX)= sqrt(TiAU/FoPi/DiAU(iX))/ZC(iX,La)  ! Bohr, JS (3.4) Debye radius via ions of only one XE
         HoF(iX)= 2.6031*ZC(iX,La)*DiAU(iX)**0.6667  ! Holtzmark field due to ions of one XE; JS (3.49); 2.60311 = 2pi(4/15)^2/3
      enddo  ! add electrons to the perturbers:

      WSr(nXE+1)= (CoSp/DeAU)**third  ! dist betw electrons; J (3.1)
      HoF(nXE+1)= 2.6031*DeAU**0.6667  ! due-to electrons Holtzmark field (3.49)
      Deb(nXE+1)= sqrt(TeAU/FoPi/DeAU)  ! electron Debye radius; JS (3.4)
      DeF(nXE+1)=        Deb(nXE+1)  ! "Full" Debye radius JS (3.5) for electrons equals to "pure-e" because no lighter particles
      DeF(4)= 1./sqrt(1./Deb(nXE+1)**2 + 1./Deb(4)**2)  ! "4" means XE=4. Full Debye radius JS (3.5) for XE=4 is Sum over e and XE=4

      DeF(3)= 1./sqrt(1./Deb(nXE+1)**2 + 1./Deb(4)**2 &  ! "3" means XE=3. ....... .... is Sum over e and XEs =3, 4
     &                                  + 1./Deb(3)**2)

      DeF(2)= 1./sqrt(1./Deb(nXE+1)**2 + 1./Deb(4)**2 &  ! "2" means XE=2..................Sum over e and XEs=2, 3, 4
     &                   + 1./Deb(3)**2 + 1./Deb(2)**2)

      DeF(1)= 1./sqrt(1./Deb(nXE+1)**2 + 1./Deb(4)**2 &  ! "1" means XE=1..................Sum over e and XEs=1, 2, 3, 4
     &                   + 1./Deb(3)**2 + 1./Deb(2)**2 &
     &                                  + 1./Deb(1)**2)

      do iX= 1, nXE+1  ! perturbing ions and electrons
        wwr    = WSr(iX)/DeF(iX)  ! ratio of Wigner to Debye radii for each type of e,i
        ipp(iX)= (1.+wwr)*exp(-1.5*wwr)  ! JS-factor Eta/pp (3.51a)
      enddo
      do iX= 1, nXE  ! perturbing ions
        irp(iX,nX) = exp(-ZC(nX,La)*ZC(iX,La)/ &  ! radiator * perturber (that may be also =nX);
     &                           WSr(iX)/TiAU )  ! JS-factor Eta/rp (3.51b) for each type of ions
      enddo
      irp(nXE+1,nX)= exp(-ZC(nX,La)*(-1. )/ &  ! same factor Eta/rp (3.51b) for e;
     &                     WSr(nXE+1) /TeAU )  ! IMPO: e-charge = -1 in Jenya's formulary

      do iX= 1, nXE  ! perturbing ions
         vel(iX)= sqrt(TiAU/MuAU/AtMass(iX))  ! thermal velo of perturbing ion as defined by JS (3.11)
      enddo
      vel(nXE+1)= sqrt(TeAU)  ! thermal velo of perturbing electrons as defined by JS (3.11)

      do iX= 1, nXE  ! perturbing ions
        fre(iX,nX) = sqrt(vel(iX)**2 + vel(nX)**2)/WSr(iX)  ! for ELs of nX, microfield frequency due to perturbers of one type JS (3.50)
      enddo
      fre(nXE+1,nX)= sqrt(vel(nXE+1)**2 + vel(nX)**2)/WSr(nXE+1)  ! microfield frequency due to perturbers electrons JS (3.50);

      do k= 1, NST(nX)  ! compute Stark FWHM of all energy levels of La,nX that CALLed "LevStW"
        if(k .eq. Nnu(nX)) cycle  ! skip nucl

        do iX= 1, nXE+1  ! perturbing ions and electrons
          Wqs(iX)= 4.32*(pqn(k,nX)**2)*HoF(iX)* &  ! A.U., LEVEL quasistatic Stark width due to micro-field of ONE type of perturbers (3.51).
     &              ipp(iX)*irp(iX,nX)/kiSS(k,nX)
          if(pqn(k,nX).eq.1 .and.  orb(k,nX).eq.0) Wqs(iX)=0.  ! 1s and 1s2 configs consist of 1 level thus no Stark splitting; Level width will be Baranger'
          if(orb(k,nX).eq.0 .and. eqEL(k,nX).eq.2) Wqs(iX)=0.  ! ns^2 outer subshell is closed thus config consists of one 1S0 level thus no Stark spliting; Level width will be Baranger'
          if(orb(k,nX).eq.1 .and. eqEL(k,nX).eq.6) Wqs(iX)=0.  ! same for np^6 outer subshell, say Ne-like 1s2 2s2 2p6 1S0 but ELs type F-like 1s2 2s 2p6 also
        enddo  ! get Wqs(iX)=0 because my code does not operate quantum numbers of inner subshells.

        do iX= 1, nXE+1  ! perturbing ions and electrons
          R352(iX)=  Wqs(iX)/fre(iX,nX)/irp(iX,nX)  ! ratio JS (3.52)
          f353(iX)= R352(iX)/(R352(iX)+0.5)  ! ratio JS (3.53)
           Sta(iX)= f353(iX) * Wqs(iX)  ! LEVEL Stark width due to perturbers of one type JS (3.54)
        enddo
        totSt = zero  ! Stark width due to perturbers of all types. JS (3.55)
        do iX= 1, nXE+1  ! perturbing ions and electrons
          totSt= totSt + Sta(iX)**1.5  ! JS (3.55)
        enddo

!******  Level Stark width due to ALL perturbers (3.55)
        LvJW(La,nX,k)= har*totSt**0.66667  ! eV; har = 27.211396eV  converts from AU to eV.

        if(LvJW(La,nX,k).lt. 0.001) cycle  ! negligible Stark, thus no need in its reduction

        k1= -1  ! preliminary value
        nDE= 77777.  ! preliminary
        do kw = 1, NST(nX)
          if(kw .eq. Nnu(nX) .or. kw.eq.k) cycle  ! skip nucl or self "k"
          if(KiSS(kw,nX) .ne. KiSS(k,nX) ) cycle  ! we look for k,kw of same SS
          if( pqn(kw,nX) .ne.  pqn(k,nX) ) cycle  ! we look for k,kw of same p.q.n.
          if(eqEL(kw,nX) .ne. eqEL(k,nX) ) cycle  ! we look for k,kw with same number of outer-shell e
          if(abs(E(kw,nX)-E(k,nX)).lt.nDE) then  ! "kw" is E-closer to "k" then previous candidate; they may differ in orb.q.n.
                  k1= kw  ! remember for print
                  nDE = abs(E(k1,nX)-E(k,nX))  ! better choise
          endif
        enddo
        if(k1 .eq. -1) then  ! didn't find a neighbour. It happens when DaBa has only one EL in some config,
!                              say C-like AI=2p6 which is highly non-H-like term with only 1 sub-level.
           LvJW(La,nX,k)= 0.  ! therefore I reduce Stark to zero.  Lor will be Baranger'
           cycle  ! k1 = -1 will be the mark of this decision.
        endif

        Frac = LvJW(La,nX,k) / (LvJW(La,nX,k) +nDE)  ! Jenya' correction
        LvJW(La,nX,k)= LvJW(La,nX,k) * Frac

        QMlimit(k,nX,La) = hBar* WoutXE(k,nX,La)  ! [eV]. Minimal width of LEVEL "k" is given
!                                                        by uncertainty principle "dE*dt > h/2pi"
        if(LvJW(La,nX,k) .LT. QMlimit(k,nX,La)) &
     &      LvJW(La,nX,k)  =   QMlimit(k,nX,La)  ! [eV];

      enddo  ! k, that is # of energy level
      Return
      END SUBROUTINE ! of 'LevStW' subr


      SUBROUTINE LineLorWi(li)  ! Compute Lorentz part of Voigt FWHM of line "li" that is "FWevLor(li,La,nX)"
      use mo1co4, nX_state=>nX
      use co4_util
      implicit none
      integer nX
      integer li, qU, qL
      qU= nUp(li)
      qL= nLo(li)
      nX= nX3(li)
      if(KiSS(qU,nX) .ne. KiSS(qL,nX)) CALL Pause1('Line betw ELs of dif SpSs')

      FWevLor(li,La,nX)= abs(LvJW(La,nX,qU) - LvJW(La,nX,qL))  ! eV;  Reduced-Stark part of Lor FWHM for Voigt FWHM
      if(pqn(qU,nX) .eq. pqn(qL,nX)+1) FWevLor(li,La,nX) = &
     &                                  FWevLor(li,La,nX)/2.  ! Jenya's empiric (?) correction (3.51) for close pqn
!                Note: "LvJW(La,nX,qU)" and "LvJW(La,nX,qL)" are J-reduced, therefore for Lines
!                type "from 2p2 to 1s2p" the line width "FWevLor(li,La)" became non-Zero.

      LineLorFWmin(li,La,nX)= abs(QMlimit(qU,nX,La) - QMlimit(qL,nX,La))  ! Only for print(45+La
      Return
      END SUBROUTINE !  subr "LineLorWi(li)"


      SUBROUTINE BEvPr()  ! For given (La,nX) compute Binding Energy of outermost electron "BE(k,nX,La)",
      use mo1co4  ! CUT ELs with BE < 0.001 by moving their POP in next GrSt
      use co4_util
      implicit none
      integer j, k

      do k= 1, NST(nX)
         BE(k,nX,La)= -13.d0  ! Preliminary value '-13' will reveal forgotten EL, see ~20 strings below
      enddo

      do j= FSS(nX), HSS(nX)
        do k= nuGS(j,nX), nuGS(j+1,nX)-1  ! non-AI ELs of j
          BE(k,nX,La)= PIR(j,nX,La)- E(k,nX)  ! high EL may get BE < 0 because of continuum lowering
        enddo

        if(nuAS(j,nX).gt.0) then
          do k= kAI1(j,nX), kAI2(j,nX)
                BE(k,nX,La) = 77777.  ! Sign 77777 will defend AI ELs from cut.
          enddo  ! Lowering of continuum cannot cut AI ELs because
        endif  ! (by definition of AI EL) their E(k,nX) > PI(j,nX)
      enddo
      BE(Nnu(nX),nX,La) = 77777.  ! Sign 77777 will defend NUCLEI from cut

!CHECK   "BE" and POPs < 0
      do k= 1, NST(nX)
        if(abs(BE(k,nX,La) +13.d0) .lt. 3.d-7) then  ! means "BE' remained initial "-13"
          write(*,'(a9,i4, a13,2i2, a23)') &
     &          'EL#', k, 'of nX, La =', nX, La, 'not given BE(k,nX,La)'
      	CALL Pause1('see the message above')
        endif

        if(POPi(k,nX,La).lt.-1.d-9) then
           write(*,'(a46, 2i2, i4)') &
     &         'In BE-check found POP < -1.d-9 in La,XE,k =', La, nX, k
           CALL Pause1('see the message above')
        endif
      enddo

!CUT-off block. On this t-step some ELs could get "BE < 1.d-3". I move POP of these ELs to GrSt of next SS
      do k= 1, NST(nX)
        if((BE(k,nX,La) .lt. 1.d-3) .AND. &  ! No binding of outermost electron and
     &      (POPi(k,nX,La).gt. zero )  ) then  ! at previous t-step "k" had POP
            POPi(nuGS(kiSS(k,nX)+1, nX), nX,La) = &
     &       POPi(nuGS(kiSS(k,nX)+1, nX), nX,La) + POPi(k,nX,La)  ! Load this POP(k) in GS of next SS
            POPi(k,nX,La)= zero  ! empty cut "k"
        endif
      enddo
      Return
      END SUBROUTINE ! of 'BEvPr' subr


      SUBROUTINE GauInstrConvo(Simu, Co)  ! Convolution with Gaussian instrumental function
      use mo1co4  ! in interval narrower than [minGaLor, maxGaLor] [eV]
      use co4_util
      implicit none
      real(8) dhv
      integer iw
      integer i1
      real(8) Simu(nvM), Co(nvM), fwPv, v0, FWins, Sver, dev, InsFunc, &
     &                                                    prF, Gauss
      do i1= 1, nvM
        Co(i1)= Simu(i1)  ! Initial
        v0 = hvV(i1)
        fwPv = Ains + Bins*(v0/1.d3) + Cins*(v0/1.d3)**2  ! quadratic fit to FWHM/hv of instrumental Gaussian:
!                                                           FWHM/hv = Ains + Bins* hv[keV] + Cins* (hv[keV])^2
        FWins= v0*fwPv  ! FWHM [eV] of instrumental Gaussian at photon energy v0.
        if(v0 .LE. minGaLor+3.*FWins) cycle
        if(v0 .GE. maxGaLor-3.*FWins) cycle
        Sver= zero  ! Svertka for v0
        prF = zero
        do iw= 2, nvM-1  ! loop over hv points in integral {...dv'}: convolution over v'
          if(hvV(iw) .LE. minGaLor) cycle
          if(hvV(iw) .GE. maxGaLor) cycle
          dhv= hvV(iw)- hvV(iw-1)  ! eV
          dev= abs(hvV(iw) - v0)  ! eV
          if(dev .gt. 2.5*FWins) cycle  ! dev too big:  exp[-(dev/[FWins/1.6651])^2] is too small [ < 4d-8]
          InsFunc = Gauss(FWins, dev)  ! Gaussian of known FWHM == FWins
          Sver = Sver+ (prF+ Simu(iw)*InsFunc)*dhv/2.
          prF  = Simu(iw) *InsFunc
        enddo
        Co(i1)= Sver
      enddo
      Return
      END SUBROUTINE ! of 'GauInstrConvo' subr


      real(8) FUNCTION Gauss(fwG, devW)  ! Gauss shape: p(v)dv= (dv/GaPa/sqpi)*exp(-[{v-v0}/GaPa]^2)
      use mo1co4  ! where GAuss PArameter "GaPa" == FWHM/1.66510922
      use co4_util
      implicit none  ! where 1.66510922 is 2*sqrt[ln(2)];  Vains, p.248; Griem3 p.54
      real(8) fwG, devW, GaPa
      Gauss= zero
      GaPa = fwG/1.66510922
      Gauss= dexp(-(devW/GaPa)**2)/GaPa/sqpi  ! Gaussian of known FWHM
      END FUNCTION 


      real(8) FUNCTION Loren(fwL, devW)  ! Lorentzian shape. Griem3 (4.3) and Wolfram MathWorld
      use mo1co4
      use co4_util
      implicit none
      real(8) fwL, devW
      Loren = (fwL/ToPi)/(devW**2 + (fwL/2.)**2)  ! Lorentzian of known FWHM (=fwL)
      END FUNCTION 


      SUBROUTINE LorInstrConvo(Simu, Co)  ! Convolution with Lorentzian instrumental function
      use mo1co4  ! in interval < [minGaLor, maxGaLor] [eV]
      use co4_util
      implicit none
      real(8) dhv
      integer iw
      integer i1
      real(8) Simu(nvM), Co(nvM), fwPv, v0, FWins, Sver, dev, InsFunc, &
     &                                       Loren, prF, prL, ArLor
      do i1= 1, nvM
        Co(i1)= Simu(i1)  ! Initial
        v0 = hvV(i1)
        fwPv = Ains + Bins*(v0/1.d3) + Cins*(v0/1.d3)**2  ! quadratic fit to FWHM/hv of instrumental Lorentzian.
!                                                           FWHM/hv = Ains + Bins* hv[keV] + Cins* (hv[keV])^2
        FWins= v0*fwPv  ! FWHM [eV] of instrumental Lorentzian at photon energy v0.
        if(v0 .LE. minGaLor+ 7.*FWins) cycle  ! at hv= 5*FWHM Lorentzian is 0.01 of peak but
        if(v0 .GE. maxGaLor- 7.*FWins) cycle  ! wings are long, therefore I normalize under-shape area to 1.
        Sver = zero  ! Svertka for v0
        ArLor= zero  ! Area under Lorentzian with peak at v0
        prF  = zero  ! previous value
        prL  = zero
        do iw= 2, nvM-1  ! loop over hv points in integral {...dv'}: convolution over v'
          if(hvV(iw) .LE. minGaLor) cycle
          if(hvV(iw) .GE. maxGaLor) cycle
          dhv= hvV(iw)- hvV(iw-1)
          dev= abs(hvV(iw) - v0)
          InsFunc= Loren(FWins, dev)  ! Lorentzian of known FWHM == FWins
          Sver = Sver + (prF+ Simu(iw)*InsFunc)*dhv/2.
          ArLor= ArLor+ (prL+ InsFunc)*dhv/2.
          prF  = Simu(iw) *InsFunc
          prL  = InsFunc
        enddo
        Co(i1)= Sver/ArLor  ! correction for out-of-[minGaLor, maxGaLor] wings (i.e. for under-shape area < 1)
!        write(342,'(a30, 2f10.4, 2e11.3, f9.2)')
!     +            'v0, ArLor, Simu, Co, dif% =',
!     +             v0/1.e3, ArLor, Simu(i1), Co(i1),
!     +                      (Co(i1)-Simu(i1))*100./Simu(i1)
      enddo
!      close(342)
      Return
      END SUBROUTINE ! of 'LorInstrConvo' subr


      subroutine PMg0()  ! For known La,nX compute transition probability
      use mo1co4  ! matrix PM(k,kf) and EL de-population rate Wout(k); also dZ/dt
      use co4_util
      implicit none
      real(8) MaxExch, POPexch
      integer k, kf, k1
      Wout = zero  ! Wout(k) is Total depletion rate of 'k' into all 'kf'=/='k'
!                         must be 1D for d02
      do k = 1, NST(nX)
        if(BE(k,nX,La) .lt. 1.d-3)    goto 3  ! dead 'k'
        do kf = 1, NST(nX)  ! to all acceptors
          if(BE(kf,nX,La) .lt. 1.d-3) cycle  ! skip dead acceptor
          if(kf .eq. k)               cycle  ! no self-service

          Wout(k)= Wout(k)    + &
     &              WInd(k,kf) +  Wab(k,kf) +    A(k,kf,nX) + &  ! 1/s, All probabs are k --> kf
     &                WI(k,kf) +  WTB(k,kf) + WAiz(k,kf,nX) + &
     &              WPhI(k,kf) +  WRR(k,kf) + WiRR(k,kf)    + &
     &               WDC(k,kf) +  WEX(k,kf) +  WDX(k,kf)
        enddo  ! kf

        WoutXE(k,nX,La)= Wout(k)  ! 3D for Stark and printOuts
        do kf = 1, NST(nX)
          if(hBar*WoutXE(k,nX,La) .gt. abs(E(k,nX)-E(kf,nX))) &  ! life-time width > DE of close levels
     &        WoutXE(k,nX,La)= Wout(k)- A(k,kf,nX)- WEX(k,kf)- WDX(k,kf)
        enddo
  3     continue
      enddo  ! k

      PM= zero  !  Probability matrix PM(k,kf) is a sum over ALL k --> kf channels
      do k = 1, NST(nX)
        if(BE(k,nX,La) .lt. 1.d-3)    cycle  ! dead 'k'
        do kf = 1, NST(nX)
          if(BE(kf,nX,La) .lt. 1.d-3) cycle  ! skip dead acceptor
          if(kf .eq. k)  PM(k,k) = -Wout(k)
      	if(kf .ne. k)  PM(k,kf) = &
     &                  WInd(k,kf) +  Wab(k,kf)  +    A(k,kf,nX) &  ! 1/s, Probabs are k --> kf
     &                +   WI(k,kf) +  WTB(k,kf)  + WAiz(k,kf,nX) &
     &                + WPhI(k,kf) +  WRR(k,kf)  + WiRR(k,kf) &
     &                +  WEX(k,kf) +  WDX(k,kf)  +  WDC(k,kf)
        enddo  ! kf
      enddo  ! k

!  For suspicious  POP(k)*PM(k,kf) > 10^17  or
!                  POP(k)*Wout(k)  > 10^17  print details in "Happened.dat", file (341
      do k  = 1, NST(nX)
      do kf = 1, NST(nX)
        if(k.eq.kf .and. Wout(k)*POPi(k,nX,La) .gt. 1.d17) then
           write(341,'(/a9, i2, a7, f7.0, a11, i3, a7, i2, a15, e9.3,&
     &                 a15, e9.3)') 'In La=', La, 'at ti=', ti*1.d12, &
     &                 'ps level #', k, 'of XE=', nX, &
     &                 'has FluxOut =', Wout(k)*POPi(k,nX,La), &
     &                 '> d17;   POP=', POPi(k,nX,La)
!           close(341)
!           write(*,'(//a56)')
!     +       'POP(k)*Wout(k) > 10^17; see details in "Happened".dat'
!           PAUSE
        endif

        if(k.ne.kf .and. abs(PM(k,kf))*POPi(k,nX,La) .gt. 1.d17) then
           write(341,'(/a9, i2, a7, f7.0, a48, i2, 2i4, a15)') &
     &         'In La=', La, 'at ti=', ti*1.d12, &
     &            'ps found |PM(k,kf)|*POPk > 10^17 for XE, k, kf=', &
     &             nX, k, kf,   ';  see details:'
           write(341,'(/a137)') 'POPk     POPkf      A        WI&
     &  WTB      WPhI      WRR       WEX       WDX       WAiz      WDC&
     &    WInd      Wab       WiRR'
           write(341,'(19e10.3)') POPi(k,nX,La), POPi(kf, nX,La), &
     &              A(k,kf,nX),  WI(k,kf), WTB(k,kf), WPhI(k,kf), &
     &              WRR(k,kf),  WEX(k,kf), WDX(k,kf), WAiz(k,kf,nX), &
     &              WDC(k,kf), WInd(k,kf), Wab(k,kf), WiRR(k,kf)
           close(341)
           write(*,'(//a55)') &
     & 	   'My STOP:  POP(k)*PM(k,kf) > 10^17; see "Happened.dat"'
           CALL Pause1('see the message above')
        endif
      enddo
      enddo

!  Population/Depopulation details for chosen EL of chosen element in chosen zone at t = "tiInf", see "Params2.inp"
      if(ti.LT.tiInf .and. tiInf.LE.tf .and. &
     &    La.eq.LaInf .and. nX.eq.nXinf)    then
        do k = 1, NST(nX)  ! consider each EL as "donor"
          do k1= 1, nqInf  ! along array "AskInf" prescribed in "Params2.inp"
            if(k.eq.AskInf(k1)) goto 1  ! for providing this "k" with W-info
          enddo
          cycle  ! for this "k" info NOT requested, check next "k"

  1       write(49,'(//a4,f6.1, a11,i1, a12,i1, a10,i3, a11,e8.3)') &
     &       'ti =', ti*1.d12, 'ps,  zone #', La, ',  element #', nX, &
     &            ',  level #', k, 'has POP=', POPi(k,nX,La)
          write(49,'(a69)') &
     & 'Its main (above 5% of highest) POP-exchange rates [1/s], namely,'

          write(49,'(a9,i3,  a8,i4,  a30,i4, a26)') 'POP(', k, &
     &      ')*W(from', k, 'to kf) - POP(kf)*W(from kf to', k, &
     &                                     ') are given in 3rd column.'

          write(49,'(a110)') 'Here POP(k) is population of level k.  W(k&
     &,kf) is probability of k --> kf transition due to all channels.'
          write(49,'(a54)') 'Columns 4-15 display probability in each ch&
     &annel.'
          write(49,'(a76)') 'For each (k,kf) 1st line displays probabili&
     &ties of k --> kf transition,'
          write(49,'(a76)') &
     &         '2nd line displays probabilities of kf --> k transition.'
          write(49,'(a61/)') &
     &        'Notation of channels is explained in manual, Section YI.'

          write(49,'(a128)')      'kf  POP(kf)  ExchRate    A       WInd&
     &     Wab      Wex      Wdx       Wi      Wphi     Waiz     WDC&
     &  WTB      WRR     WiRR'

          MaxExch= zero
          do kf = 1, NST(nX)  !  candidates for "most active partner"
            POPexch= (POPi(k,nX,La)*PM(k,kf)- POPi(kf,nX,La)*PM(kf,k))
            if(abs(POPexch) .gt. MaxExch) MaxExch = abs(POPexch)
          enddo

          do kf = 1, NST(nX)  !  candidates for "active acceptor"
            POPexch= POPi(k,nX,La)*PM(k,kf) - POPi(kf,nX,La)*PM(kf,k)
            if(abs(POPexch) .gt. MaxExch/20.) then

      	    write(49,'(i4, 19e9.2)') kf, POPi(kf,nX,La), POPexch, &
     &                 A(k,kf,nX), WInd(k,kf),  Wab(k,kf),  WEX(k,kf), &
     &               WDX(k,kf),      WI(k,kf), WPhI(k,kf), WAiz(k,kf,nX), &
     &               WDC(k,kf),     WTB(k,kf),  WRR(k,kf), WiRR(k,kf)

      	    write(49,'(e31.2, 18e9.2/)') &
     &                 A(kf,k,nX), WInd(kf,k),  Wab(kf,k),  WEX(kf,k), &
     &               WDX(kf,k),      WI(kf,k), WPhI(kf,k), WAiz(kf,k,nX), &
     &               WDC(kf,k),     WTB(kf,k),  WRR(kf,k), WiRR(kf,k)
            endif
          enddo  ! k1
        enddo  ! k
      endif
      return
      end subroutine  ! PMg0()


      SUBROUTINE SCENARIO()  ! For ALL La, prescribe input parameters
      use mo1co4, nX_state=>nX, La_state=>La  ! and calculate some other at t=ti
      use co4_util
      implicit none
      integer iw, i, La, nX, k

      do iw = 1, ntp-1
         if(tPo(iw).LE.ti .and. ti.LT.tPo(iw+1)) i = iw  ! nearest of 10 t-points before t=ti
      enddo
      frac = (ti-tPo(i)) / (tPo(i+1)-tPo(i))

      R1 = R1t(i)+ (R1t(i+1)-R1t(i))*frac  ! [cm], radius of Core
      R2 = R2t(i)+ (R2t(i+1)-R2t(i))*frac  ! [cm], radius of Halo
      HH = HHt(i)+ (HHt(i+1)-HHt(i))*frac  ! [cm], Height of plasma cylinder

      CeR(1)= R1  ! used in "write" only
      CeR(2)= R2

      do La = 1, LaMx
        Den(1,La)= ni1t(i,La)+ (ni1t(i+1,La)- ni1t(i,La))*frac  ! ion number density [i/cc] of nX=1 in La at ti
        DenI(La)= Den(1,La)  ! 1st contribution to total (all-XE) ion number density [i/cc] in zone "La" at ti
        do nX = 2, nXE  ! elements 2,3,4
          to1w= to1t(i,La,nX)+ (to1t(i+1,La,nX)- to1t(i,La,nX))*frac  ! ni(nX)/ni(1) at t(i) in La
          Den(nX,La) = Den(1,La)*	to1w
          DenI(La)   = DenI(La) + Den(nX,La)  ! all-axe ion number density [i/cc] in La
        enddo
        do nX = 1, nXE
          niFra(nX,La)= Den(nX,La)/DenI(La)
        enddo

        Te(La) = Tet(i,La)+ (Tet(i+1,La) - Tet(i,La))*frac  !  Te [eV]   at "ti" in zone #La
        Tion(La) = Te(La)  !  Ti [eV] rather uncertain but is used only in due-to-ions part of Stark
        TD(La) = TDt(i,La)+ (TDt(i+1,La) - TDt(i,La))*frac  !  Doppler temperature [eV] at "ti" in this La
        bp(La) = bpt(i,La)+ (bpt(i+1,La) - bpt(i,La))*frac  !  e-beam part of EED in zone #La
        bc(La) = bct(i,La)+ (bct(i+1,La) - bct(i,La))*frac  !  central energy [eV] of e-beam in zone #La
        bw(La) = bwt(i,La)+ (bwt(i+1,La) - bwt(i,La))*frac  !  e-beam width [eV] in zone #La

        ZC1(La) = zero  ! mean ion charge in zone "La"
        DiZ2(La)= zero  ! XE-sum of Den*Z^2 for FF emission and DebR
        do nX = 1, nXE
           ZC(nX,La)= zero  ! mean charge of ions of element nX in zone La
           do k= 1, NST(nX)
              POPi(k,nX,La) = POPf(k,nX,La)  ! load ti-POPs from "POPf"array D02-computed for previous "tf" OR loaded in Intro.
              ZC(nX,La)= ZC(nX,La)+ POPi(k,nX,La)*(kiSS(k,nX)-1)
           enddo
           ZC1(La) =  ZC1(La)+ niFra(nX,La)* ZC(nX,La)
           DiZ2(La)= DiZ2(La)+ Den(nX,La) * ZC(nX,La)**2
        enddo  ! nX
        Dene(La)= DenI(La)*ZC1(La)  ! e/cc in the zone

        Sah(La) = Dene(La)*(one-bp(La))/6.0371288d21/Te(La)**1.5  ! ZR.674; used in 3br

        distII = one/(DenI(La)**third)  ! cm; mean ion-ion distance in La;
        SigMax(La) = 3.1416*distII**2  ! Geom Upper limit on inelastic cross-sec.
      enddo  ! La
      Return
      END SUBROUTINE ! Scenario


