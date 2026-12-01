!================!
!   rd : rdslp   !
!================!
! RD $Id$
  ! Variables
! External compatibility wrapper for RDSLP_MOD's RDSLP (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
function RDSLP(X,XX,YY,N)
  use RDSLP_MOD, only: RDSLP_CHECKED => RDSLP
  implicit none
  real :: X
  real :: XX(*)
  real :: YY(*)
  integer :: N
  real :: RDSLP
  RDSLP = RDSLP_CHECKED(X,XX,YY,N)
  return
end function RDSLP
