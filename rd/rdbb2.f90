!================!
!   rd : rdbb2   !
!================!
! RD $Id$
! External compatibility wrapper for RDBB2_MOD's RDBB2 (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RDBB2()
  use RDBB2_MOD, only: RDBB2_CHECKED => RDBB2
  implicit none
  call RDBB2_CHECKED()
  return
end subroutine RDBB2
