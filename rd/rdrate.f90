!=================!
!   rd : rdrate   !
!=================!
! RD $Id$
! External compatibility wrapper for RDRATE_MOD's RDRATE (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDRATE(NSIM)
  use RDRATE_MOD, only: RDRATE_CHECKED => RDRATE
  implicit none
  integer :: NSIM
  call RDRATE_CHECKED(NSIM)
  return
end subroutine RDRATE
