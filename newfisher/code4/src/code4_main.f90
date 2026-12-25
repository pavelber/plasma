! Code4: 2-zone cylindrical plasma of stainless steel, self-consistent kinetics + radiation.
! Port of Code4.for (MS Fortran PowerStation + NAG) to GNU Fortran, see README_ru.md.
      program Code4
      use mo1co4
      use co4_util
      use co4_atomic, only: InitVoigt
      implicit none
      integer ia
      character(40) arg

      do ia = 1, command_argument_count()
        CALL get_command_argument(ia, arg)
        select case(arg)
        case('--fix-sigphi')   ! full photoionization formula, see SigPhiRow in co4_atomic.f90
          FullSigPhi= .true.
          write(*,'(/a)') ' Option: full formula of photoionization cross-section (Eix, Fix, Gix, Hix)'
        case('--fix-missing')  ! no excitation between ELs absent in "Exc...inp", see Ws in code4_rad.f90
          FixMissing= .true.
          write(*,'(/a)') ' Option: no e-impact excitation for transitions absent in Exc...inp'
        case default
          write(*,'(2a)') 'Unknown key ', trim(arg)
          STOP 1
        end select
      enddo

      CALL InitVoigt()
      CALL OpenFiles() ! Open Output files, write titles of columns
      CALL TimOn(1)
      CALL Intro()     ! Read input files; fill in atomic data arrays and
!                        initial population ("POPs") of energy levels ("ELs")
      CALL TimOff(1)
      CALL TimOn(2)
      CALL LineList()  ! Find spectral lines in full [hvmin, hvmax] interval, print file "LineList.dat"
      CALL TimOff(2)
      CALL TimOn(3)
      CALL hvPoints()  ! Build the array of hv points in full [hvMin, hvMax] interval
      CALL TimOff(3)
      FrYie = 0.       ! [J/eV/sr] t-integral of SpPow(iv) [W/eV/sr] within j-th frame

      tf= strt
      do
        ti= tf
        tf= ti+ tstep
        write(*,'(/a40, e10.4, a3)') 'Begin ti =', ti, 's:'
        if(ti.GE.StopTime) exit

        CALL TimOn(4)
        CALL SCENARIO()  ! for all La at t= ti compute R, Te, TD, DenI, ZC1, Dene, params of e-beam
        CALL TimOff(4)
        do La = 1, LaMx  ! La is zone number. La=1 is Core, La=2 is Halo
          write(*,'(a33, i2, e10.3, 2f7.0, e11.4, f10.4)') &
               'Zone, R(mm), Te, TD, ne, Z(1) :', &
                La, CeR(La)*10., Te(La), TD(La), Dene(La), ZC(1,La)

          write(30+La,'(e11.4, e10.3, 2f7.3, e11.4, 2f10.5, 3f7.2, e11.4, 3e10.3, f6.3, 2f8.2)') &  ! files "CoreInfo.dat", "HaloInfo.dat"
                ti,  CeR(La)*10., Te(La)/1.d3, TD(La)/1.d3, Dene(La), &
                ZC1(La), ZC(1,La), ZC(2,La), ZC(3,La), ZC(4,La), &  ! ZC(nX,La) is mean ion charge of (nX,La), computed in Scenario
                Den(1,La), Den(2,La), Den(3,La), Den(4,La), &       ! using "POPi", see "POPi(k,nX,La) = POPf(k,nX,La)" just there
                bp(La), bc(La)/1.d3, bw(La)/1.d3                    ! [keV]

          CALL TimOn(5)
          do nX = 1, nXE     ! For (La,nX) of t = ti.
            CALL LevStW()    ! Compute Stark FWHM [eV] of each EL. This FWHM is denoted "LvJW(La,nX,k)"
            CALL redPI()     ! For these (La,nX) for Be-like to H-like ions compute DPI(jSS,nX,La) and PIR(jSS,nX,La).
            CALL BEvPr()     ! For these (La,nX) compu Binding Energy of outermost electron "BE(k,nX,La)".
!                              Move POPs from BE-cut ELs to ground state of next SpS.
            FWkVcGAU(La,nX)= 7.7155e-5*sqrt(TD(La)/AtMass(nX))  ! Gaussian part of FWHM/hvC: thermal & hydro broadenings, see BlackFold
          enddo  ! nX
          CALL TimOff(5)

          CALL TimOn(8)
          CALL EmiAbso()  ! Compute this-La "EmTot(La,hv)" [W/cc/sr/eV] and "AbTot(La,hv)" [1/cm]
!                           via params at t=ti and POPi(k,nX,La).
          CALL TimOff(8)
        enddo  ! La

        CALL TimOn(11)
        CALL EffSpIn()  ! For all zones compute "SpInEf(La,iv)" that is mean (over zone "La") specific
!                         intensity of radiation [W/eV/sr/cm2]. Note: each zone is affected by all zones.
!                         "SpInEf(La,iv)" is needed for Win, Wab, WphI, WiRR at t= ti for d02 of POPs towards "tf".
        CALL TimOff(11)

        CALL TimOn(12)
        CALL PowYie()   ! Compute Spectral Power of from-plasma radiation [W/eV/sr] using EmTot, AmTot
!                         known for params of t=ti and POPi(k,nX,La).  Print frames in files (181 - (186
!                         and print signals of power detectors in files (187 - 189
        CALL TimOff(12)

        CALL TimOn(13)
        do La = 1, LaMx
        do nX = 1, nXE
          if(Dene(La).gt.1.e15) CALL AtKins()  ! rates and POPs from "ti" to "tf". It gives "POPf(k,nX,La)"
!                                                to be used in Scenario of NEXT "ti" as POPi(k,nX,La).
        enddo
        enddo
        CALL TimOff(13)
        CALL FlushAll()
        CALL TimReport()
      enddo                     ! next t-step, where present "tf" will be "ti"

      CALL FixLeadingZeros()    ! .ddd instead of 0.ddd, as the old compiler printed (lzfix.f90)
      STOP '   ti >= StopTime.  The End.'
      end program Code4
