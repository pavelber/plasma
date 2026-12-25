! code4_rad.f90: the time-consuming procedures of Code4, rewritten for speed (Dec 2026):
!   EmiAbso  emissivity and absorptivity of one zone
!   EffSpIn  volume- and direction-average intensity of radiation in the zones
!   Ws       transition probabilities for the rate equations
! Parallel (OpenMP). Sums are made over fixed blocks and added in a fixed order, so
! the results do not depend on the number of threads.

      SUBROUTINE EmiAbso()  ! For given "La" compute emissivity "EmTot(La,hv)" [W/cc/sr/eV]
      use mo1co4            ! and absorption coef corrected for stimulated emission "AbTot(La,hv)" [1/cm]
      use co4_util
      use co4_atomic        ! at t = ti, using all params of t= ti and POPi(EL,nX,La)
      implicit none
      integer, parameter :: nBlk = 64
      real(8), allocatable, save :: em(:,:), ab(:,:)
      real(8) :: EmiLFul(MNL), AbsoAm(MNL)    ! in-full shape BB emissivity and within-full-shape absorptivity
      real(8) :: Alfa, FWevGau, HalfLor, VoiFWHM, BEk, Ar, cAb, cEm, cAl, exBE, h, hC1
      real(8) :: exT(nvL), h2(nvL), row(nvL)
      integer :: lw, iv, kU, kL, nE, i1, i2, ib, ic, k, kf, j

!  IMPO:  This subr and Scenario are in one La-Loop of MAIN thus thermodynamic params are just for this "La"

      if(.not. allocated(em)) allocate(em(nvL,nBlk), ab(nvL,nBlk))

!*****  FF  EMISSIVITY and ABSORPTIVITY due to scattering of ALL free electrons on ions of ALL XE.
      do iv= 1, nvM
         hveV = hvV(iv)
         emisFF(iv)= 1.21d-33* (DiZ2(La)*Dene(La)/sqrt(Te(La))) &  ! [W/cc/sr/eV], BlackFold (61);
                             * exp(-hveV/Te(La))                   ! MAXWELLIAN EED.
!                          Note: "DiZ2(La)" is sum over 4 elements of their Den(nX,La)*ZC(nX,La)^2
         absoFF(iv)= 2.40062092d-37* (DiZ2(La)*Dene(La)/sqrt(Te(La))) &  ! BlackFo (70), Note 1% correction in constant
                                   / hveV**3                      &      ! fits emiFF/absoFF= 2hv/Lamb^2 in Planck.
                     * (one- exp(-hveV/Te(La)))  ! BlackFold (75): Correction for induced emission in Maxw plasma
      enddo

!*****  In-FULL-SHAPE bound-bound (BB) EMISSIVITY and within-FULL-SHAPE BB ABSORPTIVITY of each line.
!*****  Also, Lorentz and Voigt FWHMs: "FWevLor(lw,La,nX)" and "VoigtFWHM"
      do lw= 1, linM4      ! line# runs thru all XE, being numbered according to hvC(iw)
        EmiLFul(lw)= zero  ! In-Full-Shape Emissivity, W/cc/sr
        AbsoAm(lw) = zero  ! Within full-shape Absorptivity, i.e.(16) except *P(hv) thus [eV/cm]

        if(hvC(lw) .LT. 1.1*hvMin) CALL Pause1('Line with hvC < 1.1*hvMin')
        if(hvC(lw) .GT. 0.9*hvMax) CALL Pause1('Line with hvC > 0.9*hvMax')

        kU= nUp(lw)
        kL= nLo(lw)
        nE= nX3(lw)  ! nX3(lw) is  number of element that radiates line #lw
        if(KiSS(kU,nE).ne.KiSS(kL,nE)) CALL Pause1('Confusion in SS of kU, kL')

!       skip lines from non-AI dead EL and too-weak lines
        if(.not.(kU.LT.Nnu(nE) .AND. BE(kU,nE,La).LT. 1.d-3) .and. &
           .not.(POPi(kU,nE,La) .LT. 1.d-10)) then
          EmiLFul(lw)= BolJ*hvC(lw)*A(kU,kL,nE)* &            ! In-Full-Shape Emissivity, W/cc/sr; (20)
                          POPi(kU,nE,La)*Den(nE,La)/FoPi
          Alfa= zero                                          ! (nU/gU)/(nL/gL)
          if(POPi(kL,nE,La).gt.1.d-12) Alfa= &
             (POPi(kU,nE,La)/g0(kU,nE))/(POPi(kL,nE,La)/g0(kL,nE))
          AbsoAm(lw)= 1.09760936d-16*flu(kL,kU,nE)* &         ! Absorptivity (16) except "*P(hv)"; i.e. [eV/cm], see (18)
                      POPi(kL,nE,La)*Den(nE,La)*(one-Alfa)
!         Note: POPs inversion may cause Alfa>1, thus AbsoAm(lw)<0 BUT
!         SpIn remains > 0 because Abso < 0 causes (Emi/Kap) < 0  and  [1 - exp(-kL)] < 0.
        endif

        CALL LineLorWi(lw)  ! [eV]. Compute "FWevLor(lw,La,nE)" that is Lorentz part of Voigt FWHM of line "lw",
!                             due to JStark or uncertainty principle.

        if(ti.LT.tiInf .and. tiInf.LE.tf) then           ! at print-time "tiInf" print in "...LineInfo.dat"
           FWevGau= FWkVcGAU(La,nE)*hvC(lw)   ! via TD/Mi
           HalfLor= FWevLor(lw,La,nE)/2.
           VoiFWHM= HalfLor +sqrt(HalfLor**2 + FWevGau**2)
           write(45+La,'(f9.3, 2i4, f12.4, i6,a1,a9, i9,a1,a9, f8.3, &
     &            3f9.2, e12.3, f6.3)')  hvC(lw), nX3(lw),  kiSS(kU,nE), &
                eVA/hvC(lw), kU,'=',QSname(kU,nE), kL,'=',QSname(kL,nE), &
               FWkVcGAU(La,nE)*hvC(lw), LineLorFWmin(lw,La,nE), &
               FWevLor(lw,La,nE), VoiFWHM, POPi(kU,nE,La), flu(kL,kU,nE)
        endif
      enddo   ! lw loop

!*****  BB: emisBB [W/cc/sr/eV] and absoBB [1/cm], corrected for stimulated emission.
!       For each hv they include contributions from many lines due to their long wings.
!       Line wings are cut at hvC/2; the under-shape area "Ar" < 1 because of that:
!       photons of the cut wings are returned by re-norm of the area to 1.
!       (in the first two time steps emisBB, absoBB remain 0: no BB yet)
      if(ti .GE. (strt+2*tstep)) then
        CALL TimOn(9)
        !$omp parallel do schedule(dynamic,1) private(lw,nE,row,i1,i2,Ar,iv)
        do ib= 1, nBlk
          em(1:nvM,ib)= zero
          ab(1:nvM,ib)= zero
          do lw= ib, linM4, nBlk
            if(EmiLFul(lw).eq.zero .and. AbsoAm(lw).eq.zero) cycle
            nE= nX3(lw)
            CALL VoigtRow(FWevLor(lw,La,nE), FWkVcGAU(La,nE)*hvC(lw), hvC(lw), hvC(lw)/2., i1, i2, row, Ar)
            if(Ar .LT. 0.4) cycle  ! "Ar" may be small due to big dv betw hv-points.
!                                    Skip such line instead of re-norm on poor hv-interval.
            !$omp simd
            do iv= i1, i2
              em(iv,ib)= em(iv,ib)+ EmiLFul(lw)/Ar *row(iv)
              ab(iv,ib)= ab(iv,ib)+ AbsoAm(lw) /Ar *row(iv)
            enddo
          enddo
        enddo
        CALL SumBlocks(emisBB, absoBB)
        CALL TimOff(9)
      endif

!***********************  FB emissivity (due to spontaneous radiative reccombination)  and
!***********************  BF absorptivity (due to photoionization) corrected for induced radiative recombination.
!***********************  Notations  (j,k) + hv  <-->  (j+1, kf) + e  like in function "SigPhi"
!  With h = EED(FreE)/sqrt(FreE), Velo = V0*sqrt(FreE):
!    alfaFB = 1.468e-22*ne*h *(POPkf/gkf)/(POPk/gk)        induced-RR correction to BF ionization, (49)
!    absoBF = Den*POPk*SiPh*(1-alfaFB)                     (50)
!    SiRR   = SiPh *gk*hv^2/(gkf*FreE*2mc^2)               (39)
!    emisFB = ne*Den*POPkf*e*hv*Velo*EED*SiRR/4pi          (34), (28), (37)
!           = ne*Den*POPkf*e/4pi *V0*gk/gkf/2mc^2 *hv^3 *SiPh *h
!  Note: I write "1.468" instead of 2.936 because proved x2 error in alfaFB, see comments to (49) in BlackFold
      CALL TimOn(10)
      hC1= (one-bp(La))*2./sqrt(pin*Te(La))/Te(La)  ! Maxwellian part of h = hC1*exp(-FreE/Te)
      exT(1:nvM)= exp(-hvV(1:nvM)/Te(La))
      !$omp parallel do schedule(dynamic,1) private(ic,nE,k,kf,j,BEk,i1,row,cAb,cAl,cEm,exBE,h,h2,iv)
      do ib= 1, nBlk
        em(1:nvM,ib)= zero
        ab(1:nvM,ib)= zero
        do ic= ib, nChI, nBlk
          nE= chX(ic);  k= chK(ic);  kf= chKf(ic)
          if(POPi(k ,nE,La).LT.1.e-12) cycle   ! Negligible contribution
          if(POPi(kf,nE,La).LT.1.e-12) cycle
          j= KiSS(k,nE)
          BEk= Eth(k,kf,nE) - DPI(j,nE,La)     ! min hv required for (j,k)+hv --> (j+1,kf)+e  photo-ionization
          if(BEk .LT. 1.) cycle                ! We skip channel with BEk < 1eV because no reason to expect
!                                                scaling of from-FAC SigPhi over hv/BEk at so small BEk
          i1= FirstAbove(BEk+ 1.d-6)
          if(i1 .GT. nvM) cycle
          CALL SigPhiRow(k, kf, nE, BEk, i1, nvM, row)
          cAb = Den(nE,La)*POPi(k,nE,La)
          cAl = 1.46796094d-22*Dene(La)* (POPi(kf,nE,La)/g0(kf,nE)) &
                                       / (POPi(k ,nE,La)/g0(k ,nE))
          cEm = Dene(La)*Den(nE,La)*POPi(kf,nE,La)*BolJ/FoPi &
                * 5.93096887d7 *g0(k,nE)/g0(kf,nE)/1.02199815d6     ! 1.022 MeV== 2mc^2
          exBE= hC1*exp(BEk/Te(La))
          if(bp(La) .gt. zero) then            ! e-beam part of EED
            do iv= i1, nvM
              h2(iv)= Beam(hvV(iv)-BEk)
            enddo
          else
            h2(i1:nvM)= zero
          endif
          !$omp simd private(h)
          do iv= i1, nvM
            h= exBE*exT(iv)+ h2(iv)
            ab(iv,ib)= ab(iv,ib)+ cAb*row(iv)*(one- cAl*h)
            em(iv,ib)= em(iv,ib)+ cEm*row(iv)*h*hvV(iv)**3
          enddo
        enddo
      enddo
      CALL SumBlocks(emisFB, absoBF)
      CALL TimOff(10)

      do iv= 1, nvM
         emTot(La,iv)= emisBB(iv)+ emisFF(iv)+ emisFB(iv)  ! W/cc/sr/eV;
         abTot(La,iv)= absoBB(iv)+ absoFF(iv)+ absoBF(iv)  ! 1/cm
      enddo  ! iv

      if((ti.LT.tiInf) .and. (tiInf.LE.tf)) then  ! "tiInf" is print-info time.
        write(400+La,'(a98)') &                   !  La is known from "CALL EmiAbso"
         'hvKeV    emisFB     emisBB     emisFF     emiTot     absoBF     absoBB     absoFF    absoTot'
        do iv= 1, nvM
           write(400+La,'(f11.6, 8e11.4)')  hvV(iv)/1.d3, &
              emisFB(iv), emisBB(iv), emisFF(iv), emTot(La,iv), &
              absoBF(iv), absoBB(iv), absoFF(iv), abTot(La,iv)
        enddo
      endif

      contains

      real(8) function Beam(FreE)     ! EED2/sqrt(FreE), see function EED
      real(8), intent(in) :: FreE
      Beam= zero
      if(bc(La)-bw(La)/2. .lt. FreE .and. FreE .le. bc(La)+bw(La)/2.) &
         Beam= bp(La)/bw(La)/sqrt(FreE)
      end function Beam

      subroutine SumBlocks(e, b)      ! e = sum of em, b = sum of ab over the blocks
      real(8), intent(out) :: e(nvL), b(nvL)
      integer :: m
      e= zero;  b= zero
      do m= 1, nBlk
        e(1:nvM)= e(1:nvM)+ em(1:nvM,m)
        b(1:nvM)= b(1:nvM)+ ab(1:nvM,m)
      enddo
      end subroutine SumBlocks

      END SUBROUTINE EmiAbso



      SUBROUTINE EffSpIn() ! Compute "SpInEf(La,hv)" that is space- direction- average (within zone "La")
      use mo1co4           ! specific intensity of radiation  [W/eV/sr/cm2], see Manual_4 page 19.
      use co4_util
      implicit none        ! Note: In manuals "La" is denoted "b".
      real(8) :: hk(LOSnMx), rj(LOSnMx), pa5(LOSnMx), HkD, frHD, K13, K13a, K13b, frTR, &
                 kSum, rSum, sJ, a1, a2, S1, S2, t1, t2, up, eh, e3
      integer :: iv, i, iL, k, kL, j

      dh  = HH/Nh
      dr1 = R1/Nr1
      dr2 = (R2-R1)/Nr2
      Vco = HH*pin*R1**2           ! [cm3] volume of core
      Vha = HH*pin*(R2**2 -R1**2)  ! [cm3] volume of Halo
      HkD = HH/2./R1

      if(HkD.LT.HtoD(1))     STOP 'H/D < 0.05 is outside K13 mtrx.'
      if(HkD.GT.HtoD(nHDpo)) STOP 'H/D > 24.6 is outside K13 mtrx.'  ! HH/R1 = 49.2
      kL= nHDpo-1
      frHD= one                    ! for HkD = HtoD(nHDpo)
      do k = 1, nHDpo-1            ! 34 of 35 tabulated points of HtoD
         if(HtoD(k).LE.HkD .and. HkD.LT.HtoD(k+1)) then
            kL = k
            frHD = (HkD-HtoD(k)) / (HtoD(k+1)-HtoD(k))
         endif
      enddo

      do k = 1, Nh                 ! horizontal layers _|_ z axis
         hk(k)= (k-0.5)*dh         ! center of k-th layer
      enddo
      rSum = zero
      do j = Nr1+1, Nr             ! coaxial tubes within Halo (La=2)
         rj(j)= R1+ dr2*(j-0.5-Nr1)       ! [cm] center of j-th tube; R1 < rj(j) < R2
         pa5(j)= sqrt(R2**2 - rj(j)**2)
         rSum = rSum+ rj(j)
      enddo

      !$omp parallel do schedule(static) &
      !$omp private(a1,a2,S1,S2,t1,t2,K13,K13a,K13b,iL,i,frTR,up,k,j,kSum,sJ,eh,e3)
      do iv= 1, nvM
        a1 = abTot(1,iv)   ! absorption coef (corrected for induced emission) [1/cm] in Core
        S1 = zero
        if(abs(a1) .gt. 1.d-20) S1 = emTot(1,iv)/a1  ! [W/eV/sr/cm2]. Excluded /0; notice that "a1" can be negative (POPs inversion)
!                                                       but "SpIn" remains > 0 because a1 < 0 makes [1-dexp] < 0
        a2 = abTot(2,iv)   ! Halo around Core
        S2 = zero
        if(abs(a2) .gt. 1.d-20) S2 = emTot(2,iv)/a2

!  ******************* CORE (La=1).  Note: indexes of fK13(H/D,tauR) are kL & iL **********
        t1 = a1*R1
        if(t1 .gt. 2000.) then
           K13 = 1.
        else
           iL = 0
           do i = 1, nTARpo-1     ! 39 of 40 tabulated points of tauR
              if(t1.GE.tauR(i) .and. t1.LT.tauR(i+1)) then
                 iL = i
                 frTR = (t1-tauR(i)) / (tauR(i+1)-tauR(i))
              endif
           enddo     ! For t1 < tauR(1)=0.0005 remained iL=0.
           if(iL.gt.0) then
              K13a= fK13(kL,iL)   + frHD* (fK13(kL+1,iL)  - fK13(kL,iL))
              K13b= fK13(kL,iL+1) + frHD* (fK13(kL+1,iL+1)- fK13(kL,iL+1))
              K13 = K13a + frTR* (K13b-K13a)
           else   ! So small t1 does not affect K13, but K13 depe on HtoD
              K13= fK13(kL,1) + frHD* (fK13(kL+1,1) - fK13(kL,1))
           endif
        endif
        t2 = a2*(R2-R1)
        SpInEf(1,iv)= S1*(1.-exp(-t1))*K13 + &        ! [W/eV/sr/cm2]. La=1 is Core. See Jv(La=1,iv) in page 19.
                      S2*(1.-exp(-t2))*exp(-t1/2.)    ! estimate of backlighting by Halo at in-Core depth = R1/2

!***********************  Halo (La=2) *****************************************
!   For each point {hk(k), rj(j)} integral over 4pi [sr] is approximated by sum over 6
!   directions, each from dOmega = 4pi/6:
!     1: from the top, along z axis, path HH-hk(k); does not depend on j
!     2: from the bottom: set to 0. in the original code
!     3: along central side-on LoS towards z axis but only until rj(j) that is in Halo
!     4: opposite to 3rd, i.e. side-on thru Halo, Core, part of Halo to rj(j)
!     5,6: along chord _|_ to z axis and _|_ to side-on; the chord is completely in Halo
!   Directions 3-6 do not depend on k, therefore the volume integral
!     sum_k sum_j 2pi*rj*(I1(k)+ I3456(j)) = 2pi*[sum_k I1(k)* sum_j rj + Nh* sum_j rj*I3456(j)]
        up = zero
        do k = 1, Nh
           up = up+ S2*(1.-exp(-a2*(HH-hk(k))))
        enddo
        kSum = up*rSum
        eh = S2*(1-exp(-a2*(R2-R1)))*exp(-a1*2*R1) + S1*(1-exp(-a1*2*R1))  ! enters 2nd path thru Halo
        do j = Nr1+1, Nr
           e3 = exp(-a2*(rj(j)-R1))
           sJ = S2*(1-exp(-a2*(R2-rj(j)))) + eh*e3 + S2*(1-e3) + 2.*S2*(1-exp(-a2*pa5(j)))
           kSum = kSum+ Nh*rj(j)*sJ
        enddo
        SpInEf(2,iv) = dh*dr2*(ToPi*FoPi/6.*kSum)/(FoPi*Vha)   ! [W/eV/sr/cm2] in Halo (La=2), see page 20.
      enddo   ! iv

      if(ti.LT.tiInf .and. tiInf.LE.tf) then  ! at print-info time "tiInf" print in "EffSpIns.dat"
        write(61,'(a53)') 'hvKeV     Core      Halo      abRcore    abR2mR1'
        do iv= 1, nvM
          write(61,'(f10.5, 9e11.4)')   hvV(iv)/1.d3, &                       ! keV
                SpInEf(1,iv), SpInEf(2,iv), abTot(1,iv)*R1, abTot(2,iv)*(R2-R1)  ! W/eV/sr/cm2 = kW/keV/sr/cm2
        enddo
      endif
      END SUBROUTINE EffSpIn



      SUBROUTINE Ws()  ! Transition probabilities for Rate Equations
      use mo1co4       ! In each W-matrix, first index shows INITIAL EL of the transition.
      use co4_util
      use co4_atomic
      implicit none
      integer :: lw, kU, kL, k, kf, kAI, j, iv, i1, i2, ic, kd, kfd
      real(8), save :: SigNo(nQSm,nQSm)
      real(8) :: eLast
      real(8) :: Wave, DEJ, Bem, Bab, Ar, Sp, DE, BEk, h, hC1, exBE, s1, s2, s3, dhv, &
                 rate, Ejm, wFac, cRR, FreE
      real(8) :: row(nvL), exT(nvL)

      WI  = zero
      WEX = zero
      WDX = zero
      WRR = zero
      WTB = zero
      WInd= zero
      Wab = zero
      WPhI= zero
      WDC = zero
      WiRR= zero

!** Probability of bound-bound INDUCED transition down (emission) and up (absorption): Wind(U,L) and Wab(L,U)
      CALL TimOn(15)
      !$omp parallel do schedule(dynamic,16) private(kU,kL,Wave,DEJ,Bem,Bab,i1,i2,row,Ar,Sp,iv)
      do lw= 1, linM4                 ! loop over all spectral lines
         if( nX3(lw) .ne. nX) cycle   ! skip lines of another XE
         kU= nUp(lw)
         kL= nLo(lw)
         Wave= c/(hvC(lw)/hPL)  ! cm, Lambda
         DEJ = BolJ*hvC(lw)     ! photon energy, J

!  'Bem' is Einstein B coef for induced emission in kU --> kL:  A*Lam^2/2hv(J) [Hz*cm2*sr/J], Mih (73.9);  *hPL
         Bem= A(kU,kL,nX)*Wave**2/two/DEJ*hPL   ! eV*cm2*sr/J;  units for * SpIn [W/sr/eV/cm2] --> [W]=1/s
!  'Bab' is Einstein B coef for absorption in kL --> kU line
         Bab= Bem*g0(kU,nX)/g0(kL,nX)           ! Mih (73.8)

!  'Wind(U,L)' and 'Wab(L,U)' are B* integ{dv*p(v)*SpInEf(La,iv)};  'p(v)' is kL-->kU absorption line shape.
!  Line wings are cut at 0.3*hvC; under-shape area is re-norm to 1.
         CALL VoigtRow(FWevLor(lw,La,nX), FWkVcGAU(La,nX)*hvC(lw), hvC(lw), hvC(lw)*0.3, i1, i2, row, Ar)
         if(Ar .LT. 0.3) cycle   ! skip this line: insufficiently fine dv/v in hv array

         Sp = zero   ! v-integral of {dv*p(v)*SpInEff(v)} [W/eV/cm2/sr]
         !$omp simd reduction(+:Sp)
         do iv = i1, i2
            Sp= Sp+ (hvV(iv)-hvV(iv-1))*SpInEf(La,iv)*row(iv)
         enddo
         WInd(kU,kL)= Bem*Sp/Ar
         Wab (kL,kU)= Bab*Sp/Ar
      enddo   ! lw
      CALL TimOff(15)

      upTB= 200.*Te(La)    ! Maximal energy for over-energy integration in case of Maxwell EED
      if(bp(La).gt.1.d-7) upTB= 10*Te(La) +bc(La) +3.*bw(La)

!*****    One-electron Ionization-Recombination Loop:  (SS=j, k) + e  <--> (j+1, kf) + 2e
      CALL TimOn(16)
      hC1= (one-bp(La))*2./sqrt(pin*Te(La))/Te(La)  ! see EmiAbso, BF
      exT(1:nvM)= exp(-hvV(1:nvM)/Te(La))
      !$omp parallel do schedule(dynamic,8) private(k,kf,j,BEk,i1,row,exBE,s1,s2,s3,iv,dhv,FreE,h,cRR)
      do ic= 1, nChI
        if(chX(ic) .ne. nX) cycle
        k= chK(ic)
        kf= chKf(ic)
        if(BE(k ,nX,La).LT.1.d-3) cycle   ! dead "k" or "kf". It can be only non-AI EL because Nucl and AI ELs
        if(BE(kf,nX,La).LT.1.d-3) cycle   ! have BE= 77777, see subr "BEvPr".
        j= KiSS(k,nX)
        BEk= Eth(k,kf,nX) -DPI(j,nX,La)   ! ionization energy for "(j,k) + e --> (j+1,kf) +2e"
        if(.not. BEk .GT. zero) CALL Pause1('Ws: ionization energy BEk <= 0')

        if(BEk .LE. 0.99*upTB) then       ! else BEk too big for e-impact ioniz at present Te
          CALL SetChannel(k, kf, BEk)
!*****  Electron-impact ionization probability WI(k,kf) for transition   (SS=j, k) + e  --> (j+1, kf) + 2e
          WI(k,kf) = Dene(La)* RateInt(FVSinz, BEk, upTB)     ! 1/s
!*****  3Brecombination probability WTB(kf,k) in notations               (SS=j+1,kf) + 2e --> (SS=j, k) + e
          WTB(kf,k)= Dene(La)* RateInt(FVStbr, 1.d-8, upTB)
        endif

!*****  PhotoIonization probability WPhI(k,kf): (SS=j, k) + hv --> (j+1, kf) + 1e
!*****  RR probability WRR(kf,k):               (j+1, kf) + e --> (j,k) + hv
!*****  Induced RR probability WiRR(kf,k), Mihalas (74.2),(74.4); Planck scale 2*hv^3/c^2 = 5040.36*hv^3 [W/cm2/sr/eV]
!       h = EED(FreE)/sqrt(FreE) as in EmiAbso;  Velo*EED*SiRR = V0*gk/gkf/2mc^2 *hv^2 *SiPhi *h
        i1= max(2, FirstAbove(BEk))       ! photon is too small for photo-inz below i1
        s1= zero;  s2= zero;  s3= zero
        if(i1 .LE. nvM-2) then            ! "-2" needed because hvV(nvM) > hvMax
          CALL SigPhiRow(k, kf, nX, BEk, i1, nvM-2, row)
          exBE= hC1*exp(BEk/Te(La))
          !$omp simd reduction(+:s1,s2,s3) private(dhv,h)
          do iv= i1, nvM-2
            dhv= (hvV(iv)-hvV(iv-1))*row(iv)
            h  = exBE*exT(iv)
            s1 = s1+ dhv*SpInEf(La,iv)/hvV(iv)
            s2 = s2+ dhv*h*hvV(iv)**2
            s3 = s3+ dhv*h*SpInEf(La,iv)/hvV(iv)
          enddo
          if(bp(La) .gt. zero) then       ! e-beam part of EED
            do iv= i1, nvM-2
              FreE= hvV(iv)-BEk
              if(bc(La)-bw(La)/2. .lt. FreE .and. FreE .le. bc(La)+bw(La)/2.) then
                dhv= (hvV(iv)-hvV(iv-1))*row(iv)
                h  = bp(La)/bw(La)/sqrt(FreE)
                s2 = s2+ dhv*h*hvV(iv)**2
                s3 = s3+ dhv*h*SpInEf(La,iv)/hvV(iv)
              endif
            enddo
          endif
        endif
        cRR= Dene(La)* 5.93096887d7* g0(k,nX)/g0(kf,nX)/1.02199815d6  ! 1.022 MeV== 2mc^2
        WPhI(k ,kf) = FoPi/BolJ* s1          ! 1/s  PhotoIonization probability
         WRR(kf,k ) = cRR* s2                ! 1/s  RR probability
        WiRR(kf,k ) = cRR* s3/5040.36264     ! 1/s  Probability of Induced RR
      enddo        ! ic.  Closed ioniz/recomb loop
      CALL TimOff(16)

!*****  Excitation Probability matrix WEX(k,kf).  Notation (j,k) --> (j, kf>k)
!*****  DeExcitation Probability matrix WDX(kf,k)
!  Transitions absent in "Exc...inp" (~1000 per element) have mthdEX=0. In the original
!  code they are not skipped (mthdEX is compared with -7, but its initial value is 0), and
!  SigExc returns for them the value left from the previous transition, i.e. from the last
!  energy point of its deexcitation integral. For NAG D01AHF this is, in most cases, the
!  point 0.47181 of the interval. FixMissing=.false. reproduces this;
!  .true. (command-line key --fix-missing): no transition.
      CALL TimOn(17)
      SigNo = -one
      if(.not. FixMissing) then
        eLast= 1.d-8+ 0.47181d0*upTB
        kd= 0
        do k= 1, NST(nX)
          if(BE(k,nX,La).LT.1.d-3) cycle
          do kf= 1, NST(nX)
            if(KiSS(kf,nX).ne.KiSS(k,nX) .or. BE(kf,nX,La).LT.1.d-3) cycle
            DE= E(kf,nX) - E(k,nX)
            if(DE.le.zero .or. DE.ge.upTB) cycle
            if(mthdEX(k,kf,nX).ne.0) then
              kd= k;  kfd= kf
            elseif(kd.gt.0) then
              DE= E(kfd,nX) - E(kd,nX)
              CALL SetChannel(kd, kfd, DE)
              SigNo(k,kf)= SigExc(eLast+DE, kd, kfd, DE)
            endif
          enddo
        enddo
      endif
      !$omp parallel do schedule(dynamic,2) private(kf,DE)
      do k= 1, NST(nX)
        if(BE(k,nX,La).LT.1.d-3) cycle         ! dead EL
        do kf= 1, NST(nX)
          if(mthdEX(k,kf,nX).eq.0 .and. SigNo(k,kf).lt.zero) cycle  ! transition isn't described in "ExcXE...inp":  leave WEX=0
          if(KiSS(kf,nX).ne.KiSS(k,nX)) cycle  ! another SS
          if(BE(kf,nX,La) .LT. 1.d-3)   cycle  ! skip dead "kf"
          DE= E(kf,nX) - E(k,nX)               ! because of common GSs.
          if(DE.le.zero) cycle                 ! no Excitation with DE <= 0
          if(DE.ge.upTB) cycle                 ! gap too large for current Te(ti)
          CALL SetChannel(k, kf, DE, SigNo(k,kf))
          WEX(k,kf)= Dene(La)* RateInt(FVSEx, DE,    upTB)
          WDX(kf,k)= Dene(La)* RateInt(FVSDx, 1.d-8, upTB)
        enddo    ! kf
      enddo      ! k
      CALL TimOff(17)

!*****  Dielectr Capture: (j,k) + e --> (j-1,kAI).  We follow Griem3 (6.35), i.e. derive WDC from detailed balance with WAiz in high-density limit.
!                                                   Algorithm, used for "Ejm" and "WDC", is checked by exact (in LTE) Griem3 (6.34) formula
!                                                        WDC(k,kAI) = WAiz(kAI,k)*popLTE(kAI)/popLTE(k).
!                                                   tCR comparison showed "==" in all POPs  (but: we used "PI", not "PIR", for Ejm).
      do k= 1, NST(nX)                   ! All ELs.
        if(BE(k,nX,La).LT.1.d-3) cycle   ! dead EL
        j= KiSS(k,nX)
        do kAI= Nnu(nX)+1, NST(nX)            ! check all AI ELs, maybe they are coupled to "k" by AI/DC .
          if(WAiz(kAI,k,nX).lt. 10.) cycle    ! NO AI/DC channel between kAI and k
          Ejm= EAI(kAI,k,nX) + DPI(j-1,nX,La) ! EAI(kAI,k,nX) > 0 is from-FAC energy of AI transition in VACUUM. Its meaning
!                                              is E(kAI) - E(k) taken relative to common zero [which is GS of AI ion (j-1)].
!                                                                Thus EAI(kAI,k,nX) = E(kAI) - [PI(j-1) + E(k)].
!                                              Plasma reduces PI to PIR thus Ejm = E(kAI) - [PI(j-1)-DPI(j-1) + E(k)] =
!                                                                                  EAI(kAI,k,nX) + DPI(j-1,nX,La). Griem3 p.178
          if(Ejm .le. 0.) CALL Pause1('In compu WDC met Ejm < 0')

          wFac= 4.d0*(pin*a0**2*RyeV/Te(La))**1.5
          rate= wFac* (g0(kAI,nX)/g0(k,nX)) &
               * WAiz(kAI,k,nX) *dexp(-Ejm/Te(La))  ! (6.35)
          WDC(k,kAI) = Dene(La) * rate              ! (6.34)
        enddo     ! kAI
      enddo       ! k
      END SUBROUTINE Ws
