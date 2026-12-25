! co4_util.f90: wall-clock timers, messages, flushing of the output files.
! They do not change any result.
module co4_util
  implicit none
  private
  public :: TimOn, TimOff, TimReport, FlushAll, Pause1

  integer, parameter :: nTim = 20
  character(9), parameter :: tName(nTim) = [character(9) :: 'Intro', 'LineList', 'hvPoints', &
    'SCENARIO', 'LevStW', '', '', 'EmiAbso', 'EA_BB', 'EA_BF', 'EffSpIn', 'PowYie', 'AtKins', &
    'Ws', 'Ws_lines', 'Ws_ioniz', 'Ws_excit', '', 'PMg0', 'D02']
  real(8) :: tAcc(nTim) = 0.d0, tBeg(nTim) = 0.d0

contains

  real(8) function WallSec()
    integer(8) :: cnt, rate
    call system_clock(cnt, rate)
    WallSec = dble(cnt)/dble(rate)
  end function WallSec

  subroutine TimOn(it)
    integer, intent(in) :: it
    tBeg(it) = WallSec()
  end subroutine TimOn

  subroutine TimOff(it)
    integer, intent(in) :: it
    tAcc(it) = tAcc(it) + WallSec() - tBeg(it)
  end subroutine TimOff

  subroutine TimReport()                 ! total times of the run -> Timing.log
    integer :: iu, i
    open (newunit=iu, file='Timing.log')
    write (iu, '(a)') 'Wall-clock time [s]; EA_* are parts of EmiAbso; Ws, Ws_*, PMg0, D02 are parts of AtKins'
    do i = 1, nTim
      if (tName(i) /= '') write (iu, '(a10, f10.2)') tName(i), tAcc(i)
    end do
    close (iu)
  end subroutine TimReport


  subroutine FlushAll()                  ! a run that is stopped keeps the output of the finished time steps
    integer :: iu
    logical :: op
    flush (6)
    do iu = 7, 999
      inquire (unit=iu, opened=op)
      if (op) flush (iu)
    end do
  end subroutine FlushAll

  subroutine Pause1(msg)                 ! replaces PAUSE 'msg' of the original code
    ! Prints the message and waits for "go"; any other input, or no keyboard, stops the
    ! program with exit code 1. In a parallel loop the program stops at once.
!$  use omp_lib
    character(*), intent(in) :: msg
    character(8) :: ans
    integer :: ios
    logical :: par
    par = .false.
!$  par = omp_in_parallel()
    !$omp critical (co4_messages)
    write (0, '(2a)') 'PAUSE ', trim(msg)
    ans = ' ';  ios = 0
    if (.not. par) then
      write (0, '(a)') 'To resume execution, type go.  Other input will terminate the job.'
      read (*, '(a)', iostat=ios) ans
    end if
    if (ios /= 0 .or. ans(1:2) /= 'go') then
      call FlushAll()
      call exit(1)
    end if
    !$omp end critical (co4_messages)
  end subroutine Pause1

end module co4_util
