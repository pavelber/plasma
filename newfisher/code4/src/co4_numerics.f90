! co4_numerics.f90: replacements of the two NAG routines used by the original Code4
!   D01AHF -> Integrate    adaptive 7/15-point Gauss-Kronrod quadrature
!   D02EAF -> PropagatePOP exact solution of dPOP/dt = PM^T POP for the rate matrix
!                          PM frozen during the time step: POP(t+dt) = exp(PM^T dt) POP(t)
! (algorithms from Code2_Febr2026_Generic/nag_replacements_Co2_GNU.f90)
module co4_numerics
  implicit none
  private
  public :: Integrate, PropagatePOP

  abstract interface
    function integrand(x) result(y)
      real(8), intent(in) :: x
      real(8) :: y
    end function
  end interface

contains

  real(8) function Integrate(f, n, p, eps) result(ans)
    ! integral of f from p(1) to p(n); p(2:n-1) are break points (jumps of f, places
    ! where its scale changes). Error <= eps relative to the whole integral.
    procedure(integrand) :: f
    integer, intent(in)  :: n
    real(8), intent(in)  :: p(n), eps
    real(8) :: v
    integer :: i
    ans = 0.d0
    do i = 1, n - 1
      if (p(i+1) <= p(i)) cycle
      call quad(f, p(i), p(i+1), eps, abs(ans), 15, v)
      ans = ans + v
    end do
  end function Integrate

  recursive subroutine quad(f, a, b, eps, ref, depth, val)
    ! stops when the error estimate is below eps*(|val| + ref)
    procedure(integrand) :: f
    real(8), intent(in)  :: a, b, eps, ref
    integer, intent(in)  :: depth
    real(8), intent(out) :: val
    real(8), parameter :: x(8) = [0.9914553711208126d0, 0.9491079123427585d0, &
      0.8648644233597691d0, 0.7415311855993945d0, 0.5860872354676911d0, &
      0.4058451513773972d0, 0.2077849550078985d0, 0.d0]
    real(8), parameter :: wk(8) = [0.0229353220105292d0, 0.0630920926299786d0, &
      0.1047900103222502d0, 0.1406532597155259d0, 0.1690047266392679d0, &
      0.1903505780647854d0, 0.2044329400752989d0, 0.2094821410847278d0]
    real(8), parameter :: wg(4) = [0.1294849661688697d0, 0.2797053914892766d0, &
      0.3818300505051189d0, 0.4179591836734694d0]
    real(8) :: mid, half, fg, fk, ff, vl, vr, r
    integer :: i
    mid = (a + b)/2;  half = (b - a)/2
    ff = f(mid);  fk = wk(8)*ff;  fg = wg(4)*ff
    do i = 1, 7
      ff = f(mid - half*x(i)) + f(mid + half*x(i))
      fk = fk + wk(i)*ff
      if (mod(i, 2) == 0) fg = fg + wg(i/2)*ff
    end do
    val = fk*half
    r = abs(val) + ref
    if (abs(fk - fg)*abs(half) <= eps*max(1.d-50, r) .or. depth <= 0) return
    call quad(f, a, mid, eps, r/2, depth - 1, vl)
    call quad(f, mid, b, eps, r/2, depth - 1, vr)
    val = vl + vr
  end subroutine quad

  subroutine PropagatePOP(n, dt, P, y, ifail)
    ! exp(A) y with A = P^T dt: scaling A/2^s, Taylor polynomial of degree 16
    ! (Paterson-Stockmeyer, 6 products), s-nvec squarings of the matrix; the last
    ! 2^nvec factors are applied to the vector.
    integer, intent(in)    :: n
    real(8), intent(in)    :: dt, P(:,:)       ! P(from,to) [1/s], P(k,k) = -Wout(k)
    real(8), intent(inout) :: y(n)
    integer, intent(out)   :: ifail            ! 0 = OK
    integer, parameter :: nvec = 5
    real(8), parameter :: theta = 0.8d0
    real(8), allocatable :: a(:,:), a2(:,:), a3(:,:), a4(:,:), x(:,:), t(:,:), v(:), w(:)
    real(8) :: norm1, c(0:16)
    integer :: k, s, r, m, i
    allocate (a(n,n), a2(n,n), a3(n,n), a4(n,n), x(n,n), t(n,n), v(n), w(n))
    a = transpose(P(1:n,1:n))*dt
    norm1 = maxval(sum(abs(a), dim=1))
    ifail = 1
    if (.not. norm1 < 1.d30) return            ! NaN or absurd rates
    s = max(0, ceiling(log(max(norm1, 1.d-300)/theta)/log(2.d0)))
    a = a/2.d0**s
    c(0) = 1.d0
    do k = 1, 16
      c(k) = c(k-1)/dble(k)
    end do
    call pmm(a, a, a2, n);  call pmm(a2, a, a3, n);  call pmm(a2, a2, a4, n)
    x = c(16)*a4
    do m = 3, 0, -1                            ! Horner in A^4
      if (m < 3) then
        call pmm(a4, x, t, n);  x = t
      end if
      x = x + c(4*m+1)*a + c(4*m+2)*a2 + c(4*m+3)*a3
      do i = 1, n
        x(i,i) = x(i,i) + c(4*m)
      end do
    end do
    r = max(0, s - nvec)
    do k = 1, r
      call pmm(x, x, t, n);  x = t
    end do
    v = y
    do k = 1, 2**(s - r)
      w = matmul(x, v)
      v = w
    end do
    ifail = 2
    if (minval(v) < -1.d-10 .or. any(v /= v)) return
    y = v;  ifail = 0
  end subroutine PropagatePOP

  subroutine pmm(a, b, c, n)                   ! c = a*b
    ! blocked and parallel; the order of each sum is fixed, so that the result does
    ! not depend on the number of threads
    integer, intent(in)  :: n
    real(8), intent(in)  :: a(n,n), b(n,n)
    real(8), intent(out) :: c(n,n)
    integer, parameter :: jb = 32, kb = 128
    integer :: j0, j, k0, k, k1
    !$omp parallel do schedule(dynamic,1) private(j, k0, k, k1)
    do j0 = 1, n, jb
      c(:, j0:min(n, j0+jb-1)) = 0.d0
      do k0 = 1, n, kb
        k1 = min(n, k0+kb-1)
        do j = j0, min(n, j0+jb-1)
          do k = k0, k1 - 3, 4
            c(:,j) = (((c(:,j) + a(:,k)*b(k,j)) + a(:,k+1)*b(k+1,j)) &
                   + a(:,k+2)*b(k+2,j)) + a(:,k+3)*b(k+3,j)
          end do
          do k = k1 - mod(k1-k0+1, 4) + 1, k1
            c(:,j) = c(:,j) + a(:,k)*b(k,j)
          end do
        end do
      end do
    end do
  end subroutine pmm

end module co4_numerics
