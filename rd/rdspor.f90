!=================!
!   rd : rdspor   !
!=================!
! RD $Id$
! External compatibility wrapper for RDSPOR_MOD's RDSPOR (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDSPOR()
  use RDSPOR_MOD, only: RDSPOR_CHECKED => RDSPOR
  implicit none
  call RDSPOR_CHECKED()
  return
end subroutine RDSPOR
