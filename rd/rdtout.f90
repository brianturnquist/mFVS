!=================!
!   rd : rdtout   !
!=================!
! RD $Id$
! External compatibility wrapper for RDTOUT_MOD's RDTOUT (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDTOUT()
  use RDTOUT_MOD, only: RDTOUT_CHECKED => RDTOUT
  implicit none
  call RDTOUT_CHECKED()
  return
end subroutine RDTOUT
