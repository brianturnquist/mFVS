!================!
!   rd : rdtim   !
!================!
! RD $Id$
! External compatibility wrapper for RDTIM_MOD's RDTIM (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RDTIM()
  use RDTIM_MOD, only: RDTIM_CHECKED => RDTIM
  implicit none
  call RDTIM_CHECKED()
  return
end subroutine RDTIM
