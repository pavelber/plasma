! co4_atomic.f90: electron energy distribution, cross-sections, integrands of the
! e-impact rates, and the Voigt profile.  Everything takes its transition as an
! argument (or from a threadprivate context), so it can be called from parallel loops.
module co4_atomic
  use mo1co4
  use co4_numerics, only: Integrate
  implicit none
  private
  public :: EED, SigInz, SigPhiRow, SigExc, SetChannel, RateInt, FVSinz, FVStbr, FVSEx, FVSDx, &
            VoigtRow, VOIGT, InitVoigt, FirstAbove

  real(8), parameter :: V0 = 5.93096887d7      ! electron velocity = V0*sqrt(E[eV]), cm/s

  ! channel that Integrate() is working on; own copy in each thread
  integer :: cK = 0, cKf = 0
  real(8) :: cE = 0.d0                         ! ionization energy or excitation energy [eV]
  real(8) :: cSig = -1.d0                      ! >= 0: constant cross-section instead of the fit
  !$omp threadprivate(cK, cKf, cE, cSig)

  real(8), parameter :: X1 = .5246476, X2 = 1.65068, X3 = .7071068, &     ! Gauss-Hermite
                        G1 = .2562121, G2 = .2588268E-1, G3 = .2820948, HV0 = .201
  real(8) :: D0(25), D1(25), D2(25), D3(25), D4(25), HN(25), RI(15)  ! tables of VOIGT

contains

  subroutine SetChannel(k, kf, Etr, Sig0)
    integer, intent(in) :: k, kf
    real(8), intent(in) :: Etr
    real(8), intent(in), optional :: Sig0
    cK = k;  cKf = kf;  cE = Etr;  cSig = -1.d0
    if (present(Sig0)) cSig = Sig0
  end subroutine SetChannel

  real(8) function RateInt(f, a, b)            ! integral of f(E) over electron energy, E = a..b [eV]
    interface
      function f(x) result(y)
        real(8), intent(in) :: x
        real(8) :: y
      end function
    end interface
    real(8), intent(in) :: a, b
    real(8) :: p(7), t
    integer :: n, i, j
    p(1:4) = [a, a + 3*Te(La), a + 10*Te(La), a + 40*Te(La)]
    n = 4
    if (bp(La) > zero) then                    ! edges of the e-beam: jumps of EED
      p(5:6) = [bc(La) - bw(La)/2., bc(La) + bw(La)/2.]
      n = 6
    end if
    n = n + 1;  p(n) = b
    p(1:n) = min(max(p(1:n), a), b)
    do i = 2, n                                ! sort
      t = p(i);  j = i - 1
      do while (j >= 1)
        if (p(j) <= t) exit
        p(j+1) = p(j);  j = j - 1
      end do
      p(j+1) = t
    end do
    RateInt = Integrate(f, n, p(1:n), tol)
  end function RateInt

  real(8) function EED(eeV)                    ! electron energy distribution in zone La [1/eV]
    real(8), intent(in) :: eeV
    real(8) :: EED1, EED2
    EED1 = 2.*sqrt(eeV/pin/Te(La))*exp(-eeV/Te(La))/Te(La)   ! LL Statphys p 108; norm to "under-shape area=1"
    EED2 = zero
    if (bc(La)-bw(La)/2. < eeV .and. eeV <= bc(La)+bw(La)/2.) EED2 = 1./bw(La)
    EED = (one - bp(La))*EED1 + bp(La)*EED2
  end function EED

  real(8) function SigInz(eeV, k, kf, BEk)     ! e-impact ionization k --> kf [cm2]
    real(8), intent(in) :: eeV, BEk
    integer, intent(in) :: k, kf
    real(8) :: xw, yw, OM                      ! OM is Collision Strength (Omega)
    xw = eeV/BEk
    yw = one - BEk/eeV                                        ! MF Gu
    OM = Aix(k,kf,nX)*log(xw) + Bix(k,kf,nX)*yw*yw + &        ! FAC guide (2.9)
         Cix(k,kf,nX)*yw/xw + Dix(k,kf,nX)*yw/xw/xw
    SigInz = 3.8101e-16*OM/eeV/g0(k,nX)                       ! FAC guide (2.10): "in A.U. e-imp SigInz= OM/k0^2/g(k)".
    SigInz = min(max(SigInz, zero), SigMax(La))
    ! Sig < 0 can happen in case of bad interpolation between FAC points; SigMax: the scaling
    ! of from-FAC cross-secs over eeV/BEk can cause huge SigInz for "k" with small BEk.
  end function SigInz

  subroutine SigPhiRow(k, kf, nE, BEk, i1, i2, Sig)
    ! Photoionization cross-section [cm2] of (k)+hv --> (kf)+e, element nE, zone La, on
    ! the grid points hvV(i1:i2), all > BEk.  MF Gu fit:
    !       Sig = (E + F/x + G/x^2) / x^(3.5+H),   x = hv/BEk
    ! Inside a domain of the hv grid the points are a geometric progression, therefore
    ! 1/x^p is one too: only one power per 256 points is computed.
    !
    ! NOTE: the original Code4.for has a misplaced parenthesis here,
    !       Eix(k,kf,nX+ Fix/xw + Gix/xw/xw)/xw**(3.5+Hix)
    ! (Fix and Gix, ~1e-19, are added to the array INDEX and thus have no effect).
    ! Code1 and Code2 have the full formula. FullSigPhi selects: .false. = as in the
    ! original Code4, .true. = the full formula (command-line key --fix-sigphi).
    integer, intent(in)  :: k, kf, nE, i1, i2
    real(8), intent(in)  :: BEk
    real(8), intent(out) :: Sig(:)             ! Sig(iv), iv = i1..i2
    integer, parameter :: nb = 256
    real(8) :: p, q, qn(0:nb-1), a, c0, c1, c2
    integer :: is, j1, j2, ib, m, ml
    p  = 3.5 + Hix(k,kf,nE)
    c0 = Eix(k,kf,nE);  c1 = zero;  c2 = zero
    if (FullSigPhi) then
      c1 = Fix(k,kf,nE)*BEk;  c2 = Gix(k,kf,nE)*BEk**2
    end if
    do is = 1, nSeg
      j1 = max(i1, segBeg(is));  j2 = min(i2, segBeg(is+1)-1)
      if (j1 > j2) cycle
      q = (one + segD(is))**(-p)
      qn(0) = one
      do m = 1, min(nb-1, j2-j1)
        qn(m) = qn(m-1)*q
      end do
      do ib = j1, j2, nb
        a  = (hvV(ib)/BEk)**(-p)
        ml = min(nb-1, j2-ib)
        !$omp simd
        do m = 0, ml
          Sig(ib+m) = min(max(a*qn(m)*(c0 + (c1 + c2/hvV(ib+m))/hvV(ib+m)), zero), SigMax(La))
        end do
      end do
    end do
  end subroutine SigPhiRow

  real(8) function SigExc(eeV, k, kf, DE)      ! e-impact excitation k --> kf [cm2]
    real(8), intent(in) :: eeV, DE
    integer, intent(in) :: k, kf
    real(8) :: X, X2, Sig
    if (cSig >= zero) then
      SigExc = cSig;  return
    end if
    X = eeV/DE;  X2 = X*X
    Sig = zero
    select case (MthdEX(k,kf,nX))              ! # of the fitting formula
    case (5)
      Sig = Ax(k,kf,nX)/X + Bx(k,kf,nX)/X2 + Cx(k,kf,nX)/X/X2 + Dx(k,kf,nX)/X2/X2 + Ex(k,kf,nX)*log(X)/X
    case (11)                                  ! Dima Proselkov. in CODA SGM=(C+B*X1+A*X12)/(X1+D)**4/X1**E
      if (abs(X + Dx(k,kf,nX)) >= 1.e-6) &
        Sig = (Cx(k,kf,nX) + Bx(k,kf,nX)*X + Ax(k,kf,nX)*X2)/(X + Dx(k,kf,nX))**4/X**Ex(k,kf,nX)
    end select
    SigExc = min(max(Sig, zero), SigMax(La))   ! bad fits to FAC points may cause Sig < 0 or huge Sig
  end function SigExc

  ! ---- integrands of the rate coefficients, [cm3/s/eV]; the channel is set by SetChannel
  real(8) function FVSinz(eeV)
    real(8), intent(in) :: eeV
    FVSinz = EED(eeV)*V0*sqrt(eeV)*SigInz(eeV, cK, cKf, cE)
  end function FVSinz

  real(8) function FVStbr(eeV)                 ! 3B recombination (SS=j+1,kf) + 2e --> (j,k) + e
    real(8), intent(in) :: eeV
    real(8) :: SigTbr
    SigTbr = Sah(La)*SigInz(eeV+cE, cK, cKf, cE)*(eeV+cE)*g0(cK,nX)/g0(cKf,nX)/eeV
    FVStbr = EED(eeV)*V0*sqrt(eeV)*SigTbr
  end function FVStbr

  real(8) function FVSEx(eeV)
    real(8), intent(in) :: eeV
    FVSEx = EED(eeV)*V0*sqrt(eeV)*SigExc(eeV, cK, cKf, cE)
  end function FVSEx

  real(8) function FVSDx(eeV)                  ! cK is Lower EL, cKf is Upper EL
    real(8), intent(in) :: eeV
    real(8) :: SigDx
    SigDx = SigExc(eeV+cE, cK, cKf, cE)*(eeV+cE)*g0(cK,nX)/g0(cKf,nX)/eeV  ! Klein-Rosseland, Sobelman-Vainstein-Yukov, 95, p5
    FVSDx = EED(eeV)*V0*sqrt(eeV)*SigDx
  end function FVSDx

  subroutine VoigtRow(fwhmL, fwhmG, vC, halfW, i1, i2, p, Area)
    ! Voigt line shape p(iv) [1/eV] on the grid points with |hvV-vC| < halfW (they are
    ! i1..i2, iv >= 2) and its trapezoidal area over the grid.
    real(8), intent(in)    :: fwhmL, fwhmG, vC, halfW
    integer, intent(out)   :: i1, i2
    real(8), intent(inout) :: p(:)
    real(8), intent(out)   :: Area
    real(8) :: balf, y, y2, s, c, x, dx5
    integer :: iv, il, ir
    balf = (vC/fwhmG)*1.6651092/vC             ! 1.6651092= 2*Sq[ln(2)];  x = balf*|dv|
    y    = 1.665109*fwhmL/2./fwhmG
    s    = balf/1.772454                       ! renorm from "sqrt(pi)=1.7724539; Drayson" to 1, to 1/eV
    i1 = max(2, FirstAbove(vC - halfW))
    i2 = FirstAbove(vC + halfW) - 1
    if (i2 >= 1) then
      if (hvV(i2) >= vC + halfW) i2 = i2 - 1   ! strict "<"
    end if
    Area = zero
    if (i2 < i1) return
    dx5 = 5.d0/balf                            ! x < 5 for il < iv < ir
    il = min(max(FirstAbove(vC - dx5) - 1, i1 - 1), i2)
    ir = max(min(FirstAbove(vC + dx5), i2 + 1), il + 1)
    y2 = y*y
    c  = (11. - y)/.6875
    call Far(i1, il)
    do iv = il + 1, ir - 1
      x = balf*abs(hvV(iv) - vC)
      p(iv) = VOIGT(x, y)*s
    end do
    call Far(ir, i2)
    Area = (hvV(i1) - hvV(i1-1))*p(i1)/2.
    !$omp simd reduction(+:Area)
    do iv = i1 + 1, i2
      Area = Area + (hvV(iv) - hvV(iv-1))*(p(iv) + p(iv-1))/2.
    end do
    if (i2 < nvM) Area = Area + (hvV(i2+1) - hvV(i2))*p(i2)/2.
  contains
    subroutine Far(ia, ib)                     ! branches x >= 5 of VOIGT
      integer, intent(in) :: ia, ib
      integer :: i
      real(8) :: xf, f2, f1
      !$omp simd private(xf, f1, f2)
      do i = ia, ib
        xf = balf*abs(hvV(i) - vC)
        f2 = G1*(1/(y2 + (xf-X1)**2) + 1/(y2 + (xf+X1)**2)) + G2*(1/(y2 + (xf-X2)**2) + 1/(y2 + (xf+X2)**2))
        f1 = G3*(1/(y2 + (xf-X3)**2) + 1/(y2 + (xf+X3)**2))
        p(i) = s*y*merge(f2, f1, xf < c)
      end do
    end subroutine Far
  end subroutine VoigtRow

  integer function FirstAbove(h)               ! smallest iv with hvV(iv) > h (nvM+1 if none)
    real(8), intent(in) :: h
    integer :: lo, hi, m
    lo = 0;  hi = nvM + 1
    do while (hi - lo > 1)
      m = (lo + hi)/2
      if (hvV(m) > h) then
        hi = m
      else
        lo = m
      end if
    end do
    FirstAbove = hi
  end function FirstAbove

  subroutine InitVoigt()                       ! tables of VOIGT (were re-computed in every call)
    real(8) :: B(22), Cv(21), CO, Hv
    integer :: I, J
    data Cv/.7093602E-7,-.2518434E-6,.8566874E-6,-.2787638E-5,.866074E-5, &
      -.2565551E-4,.7228775E-4,-.1933631E-3,.4899520E-3, -.001173267, &
      .2648762E-2, -.005623190, .01119601, -.02084976, .03621573, &
      -.05851412, .08770816, -.121664, .15584, -.184, .2/, Hv/.201/
    B = 0.d0;  B(2) = .7093602d-7
    do I = 1, 15
      RI(I) = -I/2.
    end do
    do I = 1, 25
      HN(I) = Hv*(I-.5)
      CO = 4.*HN(I)*HN(I)/25. - 2.
      do J = 2, 21
        B(J+1) = CO*B(J) - B(J-1) + Cv(J)
      end do
      D0(I) = HN(I)*(B(22) - B(21))/5.
      D1(I) = 1. - 2.*HN(I)*D0(I)
      D2(I) = (HN(I)*D1(I) + D0(I))/RI(2)
      D3(I) = (HN(I)*D2(I) + D1(I))/RI(3)
      D4(I) = (HN(I)*D3(I) + D2(I))/RI(4)
    end do
  end subroutine InitVoigt

  real(8) function VOIGT(X, Y)                 ! Voigt shape normalized to sqrt(pi); From Drayson, JQSRT, v.16, pp.611-614, 1976
    real(8), intent(in) :: X, Y
    real(8) :: XN(15), YN(15), NBY2(19), UU, VV, U, V, Y2, DX
    integer :: I, J, N, MAXI, MINI
    data XN/10.,9.,2*8.,7.,6.,5.,4.,7*3./, YN/3*.6,.5,2*.4,4*.3,1.,.9,.8,2*.7/, &
      NBY2/9.5,9.,8.5,8.,7.5,7.,6.5,6.,5.5,5.,4.5,4.,3.5,3.,2.5,2.,1.5,1.,.5/
    Y2 = Y*Y
    if (X >= 5. .or. (Y > 1. .and. X > 1.85*(3.6-Y))) then
      if (Y < 11.-.6875*X) then
        VOIGT = TwoTerms()
      else
        VOIGT = Y*(G3/(Y2 + (X-X3)**2) + G3/(Y2 + (X+X3)**2))
      end if
    else if (Y > 1.) then                      ! continued fraction
      if (Y < 1.45) then
        I = int(11.*Y)
      else
        I = int(Y+Y)
      end if
      J = int(X+X+1.85)
      MAXI = int(XN(J)*YN(I)+.46)
      MINI = min(16, 21-2*MAXI)
      UU = Y;  VV = X
      do J = MINI, 19
        U = NBY2(J)/(UU*UU + VV*VV)
        UU = Y + U*UU
        VV = X - U*VV
      end do
      VOIGT = UU/(UU*UU + VV*VV)/1.772454
    else if (X+Y >= 5.) then
      VOIGT = TwoTerms()
    else                                       ! Dawson function and Taylor series in Y
      N  = int(X/HV0)
      DX = X - HN(N+1)
      U = (((D4(N+1)*DX + D3(N+1))*DX + D2(N+1))*DX + D1(N+1))*DX + D0(N+1)
      V = 1. - 2.*X*U
      VV = exp(Y2 - X*X)*cos(2.*X*Y)/1.128379 - Y*V
      UU = -Y
      MAXI = int(5. + (12.5-X)*.8*Y)
      do I = 2, MAXI, 2
        U = (X*V + U)/RI(I)
        V = (X*U + V)/RI(I+1)
        UU = -UU*Y2
        VV = VV + V*UU
      end do
      VOIGT = 1.128379*VV
    end if
  contains
    real(8) function TwoTerms()
      TwoTerms = Y*(G1/(Y2 + (X-X1)**2) + G1/(Y2 + (X+X1)**2) + G2/(Y2 + (X-X2)**2) + G2/(Y2 + (X+X2)**2))
    end function TwoTerms
  end function VOIGT

end module co4_atomic
